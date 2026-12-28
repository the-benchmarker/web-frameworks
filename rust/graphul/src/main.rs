mod contract;

use axum::{
    body::Bytes,
    extract::{Path, RawQuery},
    http::{HeaderMap, HeaderValue, StatusCode, Uri, header::CONTENT_TYPE},
    response::{IntoResponse, Response},
};
use graphul::{Graphul, http::Methods};

#[tokio::main]
async fn main() {
    let port = std::env::var("PORT")
        .ok()
        .and_then(|port| port.parse::<u16>().ok())
        .unwrap_or(3000);

    let mut app = Graphul::new();

    app.get("/", index);
    app.post("/user", post_user);
    app.get("/user/:id", get_user);
    app.get("/serialization", serialization);
    app.post("/deserialization", deserialization);
    app.post("/upload", upload);

    let addr = format!("0.0.0.0:{port}").parse().unwrap();
    axum::Server::bind(&addr)
        .serve(
            app.export_routes()
                .into_make_service_with_connect_info::<std::net::SocketAddr>(),
        )
        .await
        .unwrap();
}

fn json_response(body: String) -> Response {
    let mut headers = HeaderMap::new();
    headers.insert(CONTENT_TYPE, HeaderValue::from_static("application/json"));
    (StatusCode::OK, headers, body).into_response()
}

fn error_response(status: StatusCode) -> Response {
    (status, "error").into_response()
}

async fn index() -> StatusCode {
    StatusCode::OK
}

async fn post_user() -> StatusCode {
    StatusCode::OK
}

async fn get_user(Path(id): Path<String>) -> Response {
    // The `Path` extractor percent-decodes the route parameter.
    if !contract::valid_id(&id) {
        return error_response(StatusCode::BAD_REQUEST);
    }
    // The ID is validated ASCII digits, so it needs no JSON escaping.
    json_response(format!("{{\"id\":\"{id}\"}}"))
}

async fn serialization(RawQuery(query): RawQuery) -> Response {
    let Some(seed) = contract::parse_seed_query(query.as_deref().unwrap_or("")) else {
        return error_response(StatusCode::BAD_REQUEST);
    };
    // The seed is validated lowercase ASCII letters, so it needs no escaping.
    let mut body = String::with_capacity(2 + contract::ITEM_COUNT * (seed.len() + 12));
    body.push('[');
    for index in 0..contract::ITEM_COUNT {
        if index > 0 {
            body.push(',');
        }
        body.push_str("{\"seed\":\"");
        body.push_str(&seed);
        body.push_str("\"}");
    }
    body.push(']');
    json_response(body)
}

async fn deserialization(headers: HeaderMap, uri: Uri, body: Bytes) -> Response {
    let content_type = headers
        .get(CONTENT_TYPE)
        .and_then(|value| value.to_str().ok())
        .unwrap_or("");
    // Check the media type before parsing the body.
    if !contract::is_json_content_type(content_type) {
        return error_response(StatusCode::UNSUPPORTED_MEDIA_TYPE);
    }
    if uri.query().is_some_and(|query| !query.is_empty()) {
        return error_response(StatusCode::BAD_REQUEST);
    }
    match contract::deserialize_body(&body) {
        Some((count, checksum)) => {
            json_response(format!("{{\"count\":{count},\"checksum\":{checksum}}}"))
        }
        None => error_response(StatusCode::BAD_REQUEST),
    }
}

async fn upload(headers: HeaderMap, body: Bytes) -> Response {
    let content_type = headers
        .get(CONTENT_TYPE)
        .and_then(|value| value.to_str().ok())
        .unwrap_or("");
    if contract::media_essence(content_type) != "multipart/form-data" {
        return error_response(StatusCode::UNSUPPORTED_MEDIA_TYPE);
    }
    let boundary = content_type
        .parse::<mime::Mime>()
        .ok()
        .and_then(|content_type| {
            content_type
                .get_param(mime::BOUNDARY)
                .map(|param| param.as_str().to_string())
        })
        .filter(|boundary| contract::valid_boundary(boundary));
    let Some(boundary) = boundary else {
        return error_response(StatusCode::BAD_REQUEST);
    };
    let Some((first_byte, last_byte, checksum)) =
        contract::parse_multipart(body.to_vec(), &boundary).await
    else {
        return error_response(StatusCode::BAD_REQUEST);
    };
    json_response(contract::upload_json(first_byte, last_byte, &checksum))
}
