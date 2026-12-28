mod contract;

#[macro_use]
extern crate rocket;

use rocket::data::{Data, ToByteUnit};
use rocket::http::Status;
use rocket::request::{FromRequest, Outcome, Request};
use rocket::serde::json::Json;
use serde_json::Value;
use std::convert::Infallible;

/// Custom guard that captures the raw Content-Type header value.
/// Always succeeds, even when the header is missing.
struct RawContentType(String);

#[rocket::async_trait]
impl<'r> FromRequest<'r> for RawContentType {
    type Error = Infallible;

    async fn from_request(request: &'r Request<'_>) -> Outcome<Self, Self::Error> {
        let ct = request
            .headers()
            .get_one("Content-Type")
            .unwrap_or("")
            .to_string();
        Outcome::Success(RawContentType(ct))
    }
}

fn json_response(value: &Value) -> Json<Value> {
    Json(value.clone())
}

#[get("/")]
fn index() -> Status {
    Status::Ok
}

#[get("/user/<id>")]
fn get_user(id: &str) -> Result<Json<Value>, Status> {
    match contract::user(id) {
        Some(v) => Ok(json_response(&v)),
        None => Err(Status::BadRequest),
    }
}

#[post("/user")]
fn post_user() -> Status {
    Status::Ok
}

#[get("/serialization")]
fn serialization(origin: &rocket::http::uri::Origin<'_>) -> Result<Json<Value>, Status> {
    let query = origin
        .query()
        .map(|q| q.as_str().to_string())
        .unwrap_or_default();
    match contract::serialize(&query) {
        Some(v) => Ok(json_response(&v)),
        None => Err(Status::BadRequest),
    }
}

#[post("/deserialization", data = "<data>")]
async fn deserialization(
    data: Data<'_>,
    origin: &rocket::http::uri::Origin<'_>,
    ct: RawContentType,
) -> Result<Json<Value>, Status> {
    if !contract::is_json(&ct.0) {
        return Err(Status::UnsupportedMediaType);
    }
    if origin.query().is_some_and(|q| !q.is_empty()) {
        return Err(Status::BadRequest);
    }
    let body = data
        .open(2.megabytes())
        .into_bytes()
        .await
        .map_err(|_| Status::BadRequest)?
        .into_inner();
    match contract::deserialize(&body) {
        Some(v) => Ok(json_response(&v)),
        None => Err(Status::BadRequest),
    }
}

#[post("/upload", data = "<data>")]
async fn upload(data: Data<'_>, ct: RawContentType) -> Result<Json<Value>, Status> {
    if contract::media(&ct.0) != "multipart/form-data" {
        return Err(Status::UnsupportedMediaType);
    }
    if !contract::valid_multipart(&ct.0) {
        return Err(Status::BadRequest);
    }
    let Ok(m) = ct.0.parse::<mime::Mime>() else {
        return Err(Status::BadRequest);
    };
    let Some(boundary) = m.get_param("boundary") else {
        return Err(Status::BadRequest);
    };
    let boundary = boundary.as_str().to_string();

    let body = data
        .open(10.megabytes())
        .into_bytes()
        .await
        .map_err(|_| Status::BadRequest)?
        .into_inner();
    let Some(file_content) = contract::parse_multipart(body, &boundary).await else {
        return Err(Status::BadRequest);
    };

    let mut hash = contract::FileHash::new();
    hash.update(&file_content);
    Ok(json_response(&hash.finish()))
}

#[launch]
fn rocket() -> _ {
    let mut config = rocket::config::Config::default();
    config.address = std::net::Ipv4Addr::new(0, 0, 0, 0).into();
    config.port = 3000;
    config.log_level = rocket::config::LogLevel::Off;
    rocket::build().configure(config).mount(
        "/",
        routes![
            index,
            get_user,
            post_user,
            serialization,
            deserialization,
            upload
        ],
    )
}
