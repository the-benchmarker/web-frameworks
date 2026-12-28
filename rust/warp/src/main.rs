mod contract;

use bytes::Bytes;
use serde_json::Value;
use std::{collections::HashMap, convert::Infallible};
use warp::Filter;
use warp::http::{HeaderMap, StatusCode};
use warp::reply::Reply;

fn json_response(value: Value) -> warp::reply::Response {
    let body = serde_json::to_string(&value).unwrap_or_default();
    warp::reply::with_header(
        warp::reply::with_status(body, StatusCode::OK),
        "content-type",
        "application/json",
    )
    .into_response()
}

fn error_response(status: StatusCode) -> warp::reply::Response {
    warp::reply::with_status("", status).into_response()
}

async fn handle_user(id: String) -> Result<warp::reply::Response, Infallible> {
    match contract::user(&id) {
        Some(v) => Ok(json_response(v)),
        None => Ok(error_response(StatusCode::BAD_REQUEST)),
    }
}

async fn handle_serialization(query: String) -> Result<warp::reply::Response, Infallible> {
    match contract::serialize(&query) {
        Some(v) => Ok(json_response(v)),
        None => Ok(error_response(StatusCode::BAD_REQUEST)),
    }
}

async fn handle_deserialization(
    query: HashMap<String, String>,
    headers: HeaderMap,
    body: Bytes,
) -> Result<warp::reply::Response, Infallible> {
    let ct = headers
        .get("content-type")
        .and_then(|v| v.to_str().ok())
        .unwrap_or("");
    if !contract::is_json(ct) {
        return Ok(error_response(StatusCode::UNSUPPORTED_MEDIA_TYPE));
    }
    if !query.is_empty() {
        return Ok(error_response(StatusCode::BAD_REQUEST));
    }
    match contract::deserialize(&body) {
        Some(v) => Ok(json_response(v)),
        None => Ok(error_response(StatusCode::BAD_REQUEST)),
    }
}

async fn handle_upload(
    headers: HeaderMap,
    body: Bytes,
) -> Result<warp::reply::Response, Infallible> {
    let ct = headers
        .get("content-type")
        .and_then(|v| v.to_str().ok())
        .unwrap_or("");
    if contract::media(ct) != "multipart/form-data" {
        return Ok(error_response(StatusCode::UNSUPPORTED_MEDIA_TYPE));
    }
    if !contract::valid_multipart(ct) {
        return Ok(error_response(StatusCode::BAD_REQUEST));
    }
    let Ok(m) = ct.parse::<mime::Mime>() else {
        return Ok(error_response(StatusCode::BAD_REQUEST));
    };
    let Some(boundary) = m.get_param("boundary") else {
        return Ok(error_response(StatusCode::BAD_REQUEST));
    };
    let boundary = boundary.as_str().to_string();

    let Some(file_content) = contract::parse_multipart(body.to_vec(), &boundary).await else {
        return Ok(error_response(StatusCode::BAD_REQUEST));
    };

    let mut hash = contract::FileHash::new();
    hash.update(&file_content);
    Ok(json_response(hash.finish()))
}

#[tokio::main]
async fn main() {
    // GET /
    let index = warp::path::end()
        .and(warp::get())
        .map(|| error_response(StatusCode::OK));

    // GET /user/{id}
    let user_get = warp::path!("user" / String)
        .and(warp::get())
        .and_then(handle_user);

    // POST /user
    let user_post = warp::path("user")
        .and(warp::path::end())
        .and(warp::post())
        .map(|| error_response(StatusCode::OK));

    // GET /serialization?seed=...
    let serialization = warp::path("serialization")
        .and(warp::path::end())
        .and(warp::get())
        .and(warp::filters::query::raw())
        .and_then(handle_serialization);

    // POST /deserialization
    let deserialization = warp::path("deserialization")
        .and(warp::path::end())
        .and(warp::post())
        .and(warp::query::<HashMap<String, String>>())
        .and(warp::header::headers_cloned())
        .and(warp::body::bytes())
        .and_then(handle_deserialization);

    // POST /upload
    let upload = warp::path("upload")
        .and(warp::path::end())
        .and(warp::post())
        .and(warp::header::headers_cloned())
        .and(warp::body::bytes())
        .and_then(handle_upload);

    let routes = index
        .or(user_get)
        .or(user_post)
        .or(serialization)
        .or(deserialization)
        .or(upload);

    warp::serve(routes).run(([0, 0, 0, 0], 3000)).await;
}
