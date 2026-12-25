mod contract;
use axum::{
    body::Bytes,
    extract::{DefaultBodyLimit, Multipart, Path, RawQuery},
    http::{header::CONTENT_TYPE, HeaderMap, StatusCode, Uri},
    response::{IntoResponse, Response},
    routing::{get, post},
    Json, Router,
};
use serde_json::Value;

fn reply(value: Option<Value>) -> Response {
    match value {
        Some(value) => Json(value).into_response(),
        None => StatusCode::BAD_REQUEST.into_response(),
    }
}

fn content_type(headers: &HeaderMap) -> &str {
    headers.get(CONTENT_TYPE).and_then(|v| v.to_str().ok()).unwrap_or("")
}

async fn user(Path(id): Path<String>) -> Response { reply(contract::user(&id)) }
async fn serialize(RawQuery(query): RawQuery) -> Response {
    reply(contract::serialize(query.as_deref().unwrap_or("")))
}
async fn deserialize(uri: Uri, headers: HeaderMap, body: Bytes) -> Response {
    if !contract::is_json(content_type(&headers)) { return StatusCode::UNSUPPORTED_MEDIA_TYPE.into_response(); }
    if uri.query().is_some_and(|q| !q.is_empty()) { return StatusCode::BAD_REQUEST.into_response(); }
    reply(contract::deserialize(&body))
}
async fn upload(
    headers: HeaderMap,
    multipart: Result<Multipart, axum::extract::multipart::MultipartRejection>,
) -> Response {
    let ct = content_type(&headers);
    if contract::media(ct) != "multipart/form-data" { return StatusCode::UNSUPPORTED_MEDIA_TYPE.into_response(); }
    if !contract::valid_multipart(ct) { return StatusCode::BAD_REQUEST.into_response(); }
    let Ok(mut multipart) = multipart else { return StatusCode::BAD_REQUEST.into_response() };
    let mut file = None;
    loop {
        let field = match multipart.next_field().await {
            Ok(Some(field)) => field,
            Ok(None) => break,
            Err(_) => return StatusCode::BAD_REQUEST.into_response(),
        };
        if field.name() != Some("file") { continue; }
        match field.file_name() {
            Some("") => continue,
            None => return StatusCode::BAD_REQUEST.into_response(),
            Some(_) => (),
        }
        if file.is_some() { return StatusCode::BAD_REQUEST.into_response(); }
        let mut hash = contract::FileHash::new();
        let mut field = field;
        loop {
            match field.chunk().await {
                Ok(Some(chunk)) => hash.update(&chunk),
                Ok(None) => break,
                Err(_) => return StatusCode::BAD_REQUEST.into_response(),
            }
        }
        file = Some(hash.finish());
    }
    reply(file)
}

#[tokio::main]
async fn main() {
    let app = Router::new()
        .route("/", get(|| async {}))
        .route("/user/{id}", get(user))
        .route("/user", post(|| async {}))
        .route("/serialization", get(serialize))
        .route("/deserialization", post(deserialize))
        .route("/upload", post(upload))
        .layer(DefaultBodyLimit::disable());
    let listener = tokio::net::TcpListener::bind("0.0.0.0:3000").await.unwrap();
    axum::serve(listener, app).await.unwrap();
}
