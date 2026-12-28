mod contract;

use http_body_util::BodyExt;
use serde_json::Value;
use silent::prelude::*;

fn json_response(value: &Value) -> Response {
    Response::json(value)
}

fn error_response(status: StatusCode) -> Response {
    Response::empty().with_status(status)
}

async fn index(_req: Request) -> Result<Response> {
    Ok(Response::empty())
}

async fn get_user(req: Request) -> Result<Response> {
    let id = req.get_path_params::<String>("id").unwrap_or_default();
    match contract::user(&id) {
        Some(v) => Ok(json_response(&v)),
        None => Ok(error_response(StatusCode::BAD_REQUEST)),
    }
}

async fn post_user(_req: Request) -> Result<Response> {
    Ok(Response::empty())
}

async fn serialization(req: Request) -> Result<Response> {
    let query = req.uri().query().unwrap_or("").to_string();
    match contract::serialize(&query) {
        Some(v) => Ok(json_response(&v)),
        None => Ok(error_response(StatusCode::BAD_REQUEST)),
    }
}

async fn deserialization(mut req: Request) -> Result<Response> {
    let ct = req
        .headers()
        .get("content-type")
        .and_then(|v| v.to_str().ok())
        .unwrap_or("")
        .to_string();
    if !contract::is_json(&ct) {
        return Ok(error_response(StatusCode::UNSUPPORTED_MEDIA_TYPE));
    }
    if req.uri().query().is_some_and(|q| !q.is_empty()) {
        return Ok(error_response(StatusCode::BAD_REQUEST));
    }
    let body = req.take_body();
    let body_bytes = match body.collect().await {
        Ok(collected) => collected.to_bytes(),
        Err(_) => return Ok(error_response(StatusCode::BAD_REQUEST)),
    };
    match contract::deserialize(&body_bytes) {
        Some(v) => Ok(json_response(&v)),
        None => Ok(error_response(StatusCode::BAD_REQUEST)),
    }
}

async fn upload(mut req: Request) -> Result<Response> {
    let ct = req
        .headers()
        .get("content-type")
        .and_then(|v| v.to_str().ok())
        .unwrap_or("")
        .to_string();
    if contract::media(&ct) != "multipart/form-data" {
        return Ok(error_response(StatusCode::UNSUPPORTED_MEDIA_TYPE));
    }
    if !contract::valid_multipart(&ct) {
        return Ok(error_response(StatusCode::BAD_REQUEST));
    }
    let Ok(m) = ct.parse::<mime::Mime>() else {
        return Ok(error_response(StatusCode::BAD_REQUEST));
    };
    let Some(boundary) = m.get_param("boundary") else {
        return Ok(error_response(StatusCode::BAD_REQUEST));
    };
    let boundary = boundary.as_str().to_string();

    let body = req.take_body();
    let body_bytes = match body.collect().await {
        Ok(collected) => collected.to_bytes(),
        Err(_) => return Ok(error_response(StatusCode::BAD_REQUEST)),
    };
    let Some(file_content) = contract::parse_multipart(body_bytes.to_vec(), &boundary).await else {
        return Ok(error_response(StatusCode::BAD_REQUEST));
    };

    let mut hash = contract::FileHash::new();
    hash.update(&file_content);
    Ok(json_response(&hash.finish()))
}

#[tokio::main]
async fn main() {
    let route = Route::new("")
        .get(index)
        .append(
            Route::new("user")
                .post(post_user)
                .append(Route::new("<id>").get(get_user)),
        )
        .append(Route::new("serialization").get(serialization))
        .append(Route::new("deserialization").post(deserialization))
        .append(Route::new("upload").post(upload));

    Server::new()
        .bind("0.0.0.0:3000".parse().unwrap())
        .serve(route)
        .await;
}
