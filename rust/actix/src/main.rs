mod contract;

use actix_multipart::Multipart;
use actix_web::{App, HttpRequest, HttpResponse, HttpServer, http::header::CONTENT_TYPE, web};
use futures_util::StreamExt;

/// Accommodates the load payloads (a 256 KiB file plus multipart framing)
/// with headroom; the scenario prescribes no universal request-size limit.
const MAX_PAYLOAD: usize = 16 * 1024 * 1024;

fn port() -> u16 {
    std::env::var("PORT")
        .ok()
        .and_then(|port| port.parse().ok())
        .unwrap_or(3000)
}

#[actix_web::main]
async fn main() -> std::io::Result<()> {
    HttpServer::new(|| {
        App::new()
            .app_data(web::PayloadConfig::new(MAX_PAYLOAD))
            .route("/", web::get().to(index))
            .route("/user", web::post().to(post_user))
            .route("/user/{id}", web::get().to(get_user))
            .route("/serialization", web::get().to(serialization))
            .route("/deserialization", web::post().to(deserialization))
            .route("/upload", web::post().to(upload))
    })
    .tcp_nodelay(true)
    .bind(("0.0.0.0", port()))?
    .run()
    .await
}

fn json_response(body: String) -> HttpResponse {
    HttpResponse::Ok()
        .content_type("application/json")
        .body(body)
}

fn bad_request() -> HttpResponse {
    HttpResponse::BadRequest().finish()
}

async fn index() -> HttpResponse {
    HttpResponse::Ok().finish()
}

async fn post_user() -> HttpResponse {
    HttpResponse::Ok().finish()
}

async fn get_user(id: web::Path<String>) -> HttpResponse {
    // `web::Path` percent-decodes the route parameter.
    let id = id.into_inner();
    if !contract::valid_id(&id) {
        return bad_request();
    }
    // The ID is validated ASCII digits, so it needs no JSON escaping.
    json_response(format!("{{\"id\":\"{id}\"}}"))
}

async fn serialization(req: HttpRequest) -> HttpResponse {
    let Some(seed) = contract::parse_seed_query(req.query_string()) else {
        return bad_request();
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

async fn deserialization(req: HttpRequest, body: web::Bytes) -> HttpResponse {
    let content_type = req
        .headers()
        .get(CONTENT_TYPE)
        .and_then(|value| value.to_str().ok())
        .unwrap_or("");
    // Check the media type before parsing the body.
    if !contract::is_json_content_type(content_type) {
        return HttpResponse::UnsupportedMediaType().finish();
    }
    if !req.query_string().is_empty() {
        return bad_request();
    }
    match contract::deserialize_body(&body) {
        Some((count, checksum)) => {
            json_response(format!("{{\"count\":{count},\"checksum\":{checksum}}}"))
        }
        None => bad_request(),
    }
}

async fn upload(req: HttpRequest, payload: web::Payload) -> HttpResponse {
    let content_type = req
        .headers()
        .get(CONTENT_TYPE)
        .and_then(|value| value.to_str().ok())
        .unwrap_or("");
    // Check the media type before parsing the body.
    if contract::media_essence(content_type) != "multipart/form-data" {
        return HttpResponse::UnsupportedMediaType().finish();
    }
    let boundary = content_type
        .parse::<mime::Mime>()
        .ok()
        .and_then(|content_type| {
            content_type
                .get_param(mime::BOUNDARY)
                .map(|param| param.as_str().to_string())
        });
    if !boundary.as_deref().is_some_and(contract::valid_boundary) {
        return bad_request();
    }

    let mut multipart = Multipart::new(req.headers(), payload);
    let mut file = None;
    while let Some(item) = multipart.next().await {
        let mut field = match item {
            Ok(field) => field,
            Err(_) => return bad_request(),
        };
        // Unconsumed fields are drained automatically when advancing.
        if field.name() != Some("file") {
            continue;
        }
        match field
            .content_disposition()
            .and_then(|disposition| disposition.get_filename())
        {
            // An unselected file input (`filename=""`) is ignored.
            Some("") => continue,
            // A text field named `file` is not an uploaded file.
            None => return bad_request(),
            Some(_) => {}
        }
        if file.is_some() {
            return bad_request();
        }
        let mut hash = contract::FileHash::new();
        while let Some(chunk) = field.next().await {
            match chunk {
                Ok(chunk) => hash.update(&chunk),
                Err(_) => return bad_request(),
            }
        }
        file = Some(hash.finish());
    }

    let Some((first_byte, last_byte, checksum)) = file else {
        return bad_request();
    };
    json_response(contract::upload_json(first_byte, last_byte, &checksum))
}
