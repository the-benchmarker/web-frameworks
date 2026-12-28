mod contract;

use http_body_util::BodyExt;
use serde_json::Value;
use tako::body::TakoBody;
use tako::prelude::*;
use tako::router::Router;
use tako::{PerThreadConfig, serve_per_thread};

fn json_response(value: &Value) -> Response {
    let body = serde_json::to_string(value).unwrap_or_default();
    let mut resp = Response::new(TakoBody::from(body));
    *resp.status_mut() = StatusCode::OK;
    resp.headers_mut()
        .insert("content-type", "application/json".parse().unwrap());
    resp
}

fn error_response(status: StatusCode) -> Response {
    let mut resp = Response::new(TakoBody::from(""));
    *resp.status_mut() = status;
    resp
}

async fn handle_index(_req: Request) -> Response {
    error_response(StatusCode::OK)
}

async fn handle_user(req: Request) -> Response {
    let uri = req.uri();
    let path = uri.path();
    let id = path.strip_prefix("/user/").unwrap_or("");
    match contract::user(id) {
        Some(v) => json_response(&v),
        None => error_response(StatusCode::BAD_REQUEST),
    }
}

async fn handle_user_post(_req: Request) -> Response {
    error_response(StatusCode::OK)
}

async fn handle_serialization(req: Request) -> Response {
    let query = req.uri().query().unwrap_or("").to_string();
    match contract::serialize(&query) {
        Some(v) => json_response(&v),
        None => error_response(StatusCode::BAD_REQUEST),
    }
}

async fn handle_deserialization(req: Request) -> Response {
    let ct = req
        .headers()
        .get("content-type")
        .and_then(|v| v.to_str().ok())
        .unwrap_or("");
    if !contract::is_json(ct) {
        return error_response(StatusCode::UNSUPPORTED_MEDIA_TYPE);
    }
    if req.uri().query().is_some_and(|q| !q.is_empty()) {
        return error_response(StatusCode::BAD_REQUEST);
    }
    let (_parts, body) = req.into_parts();
    let body_bytes = match body.collect().await {
        Ok(collected) => collected.to_bytes(),
        Err(_) => return error_response(StatusCode::BAD_REQUEST),
    };
    match contract::deserialize(&body_bytes) {
        Some(v) => json_response(&v),
        None => error_response(StatusCode::BAD_REQUEST),
    }
}

async fn handle_upload(req: Request) -> Response {
    let ct = req
        .headers()
        .get("content-type")
        .and_then(|v| v.to_str().ok())
        .unwrap_or("");
    if contract::media(ct) != "multipart/form-data" {
        return error_response(StatusCode::UNSUPPORTED_MEDIA_TYPE);
    }
    if !contract::valid_multipart(ct) {
        return error_response(StatusCode::BAD_REQUEST);
    }
    let Ok(m) = ct.parse::<mime::Mime>() else {
        return error_response(StatusCode::BAD_REQUEST);
    };
    let Some(boundary) = m.get_param("boundary") else {
        return error_response(StatusCode::BAD_REQUEST);
    };
    let boundary = boundary.as_str().to_string();

    let (_parts, body) = req.into_parts();
    let body_bytes = match body.collect().await {
        Ok(collected) => collected.to_bytes(),
        Err(_) => return error_response(StatusCode::BAD_REQUEST),
    };
    let Some(file_content) = contract::parse_multipart(body_bytes.to_vec(), &boundary).await else {
        return error_response(StatusCode::BAD_REQUEST);
    };

    let mut hash = contract::FileHash::new();
    hash.update(&file_content);
    json_response(&hash.finish())
}

fn main() -> std::io::Result<()> {
    let mut router = Router::new();
    router.get("/", handle_index);
    router.post("/user", handle_user_post);
    router.get("/user/{id}", handle_user);
    router.get("/serialization", handle_serialization);
    router.post("/deserialization", handle_deserialization);
    router.post("/upload", handle_upload);

    serve_per_thread("0.0.0.0:3000", router, PerThreadConfig::default())
}
