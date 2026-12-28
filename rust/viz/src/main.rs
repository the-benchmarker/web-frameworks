#![deny(warnings)]

//! the-benchmarker/web-frameworks v2 contract app on viz.
//! See SCENARIO.md (v2 six-route scenario) for the contract.
//!
//! viz does not send a `Date` header, so every successful response carries one.
//! Request bodies are read fully (Content-Length or chunked) before the media
//! type is checked. Uploads are decoded with `multer`: viz's own multipart
//! extractor (`form-data` 0.6) spins forever on truncated or mismatched
//! bodies instead of failing, which would violate the contract's 400 responses.

mod contract;

use std::net::SocketAddr;

use serde::Serialize;
use sha2::{Digest, Sha256};
use tokio::net::TcpListener;
use viz::header::HeaderValue;
use viz::{
    IntoResponse, Request, RequestExt, Response, ResponseExt, Result, Router, StatusCode, serve,
};

#[derive(Serialize)]
struct User<'a> {
    id: &'a str,
}

#[derive(Clone, Copy, Serialize)]
struct Seed<'a> {
    seed: &'a str,
}

fn bad_request() -> viz::Error {
    StatusCode::BAD_REQUEST.into_error()
}

fn status_error(status: StatusCode) -> viz::Error {
    status.into_error()
}

fn date_header() -> HeaderValue {
    HeaderValue::from_str(&contract::http_date_now()).expect("an HTTP date is a valid header value")
}

/// Builds a response with the status and a `Date` header, as required of every
/// successful response.
fn respond(status: StatusCode) -> Response {
    let mut response = Response::empty();
    *response.status_mut() = status;
    response.headers_mut().insert("date", date_header());
    response
}

/// Builds a JSON response with the status, content type, and `Date` header.
fn respond_json(status: StatusCode, value: &impl Serialize) -> Response {
    let mut response = Response::json(value).unwrap_or_else(|_| Response::empty());
    *response.status_mut() = status;
    response.headers_mut().insert("date", date_header());
    response
}

fn upload_summary(data: &[u8]) -> contract::Upload {
    contract::Upload {
        first_byte: data.first().copied(),
        last_byte: data.last().copied(),
        checksum: base16ct::lower::encode_string(&Sha256::digest(data)),
    }
}

async fn index(_: Request) -> Result<Response> {
    Ok(respond(StatusCode::OK))
}

async fn create_user(_: Request) -> Result<Response> {
    Ok(respond(StatusCode::OK))
}

async fn show_user(req: Request) -> Result<Response> {
    let raw = req.param::<String>("id").map_err(|_| bad_request())?;
    let Some(id) = contract::user_id(&raw) else {
        return Err(bad_request());
    };
    Ok(respond_json(StatusCode::OK, &User { id: &id }))
}

async fn serialization(req: Request) -> Result<Response> {
    let Some(seed) = contract::serialization_seed(req.query_string().unwrap_or("")) else {
        return Err(bad_request());
    };
    let items: Vec<Seed> = (0..100).map(|_| Seed { seed: &seed }).collect();
    Ok(respond_json(StatusCode::OK, &items))
}

async fn deserialization(mut req: Request) -> Result<Response> {
    let content_type: String = req.header("content-type").unwrap_or_default();
    // The body is read before the media type is checked so that keep-alive
    // connections stay in sync; the type is still checked before parsing.
    let body = req.bytes().await.map_err(|_| bad_request())?;
    if !contract::is_json_media_type(&content_type) {
        return Err(status_error(StatusCode::UNSUPPORTED_MEDIA_TYPE));
    }
    if req.query_string().is_some_and(|query| !query.is_empty()) {
        return Err(bad_request());
    }
    let summary = contract::deserialize_summary(&body).ok_or_else(bad_request)?;
    Ok(respond_json(StatusCode::OK, &summary))
}

async fn upload(mut req: Request) -> Result<Response> {
    let content_type: String = req.header("content-type").unwrap_or_default();
    if !contract::media_type(&content_type).eq_ignore_ascii_case("multipart/form-data") {
        return Err(status_error(StatusCode::UNSUPPORTED_MEDIA_TYPE));
    }
    // The boundary must be present and follow RFC 2046 before parsing; `@` is
    // rejected even inside quotes.
    let boundary = match multer::parse_boundary(&content_type) {
        Ok(boundary) if contract::valid_boundary(&boundary) => boundary,
        _ => return Err(bad_request()),
    };

    let body = req.bytes().await.map_err(|_| bad_request())?;
    let stream = futures_util::stream::iter([Ok::<_, std::convert::Infallible>(body.to_vec())]);
    let mut form = multer::Multipart::new(stream, boundary);
    let mut file = None;
    loop {
        let part = match form.next_field().await {
            Ok(Some(part)) => part,
            Ok(None) => break,
            Err(_) => return Err(bad_request()),
        };
        // An empty filename is an unselected file input; other fields are ignored.
        if part.name() != Some("file") || part.file_name() == Some("") {
            continue;
        }
        // A `file` part without a filename is a text field, and a second
        // uploaded file is a repeated part: both are rejected.
        if part.file_name().is_none() || file.is_some() {
            return Err(bad_request());
        }
        let data = part.bytes().await.map_err(|_| bad_request())?;
        file = Some(upload_summary(&data));
    }
    let summary = file.ok_or_else(bad_request)?;
    Ok(respond_json(StatusCode::OK, &summary))
}

#[tokio::main]
async fn main() -> std::io::Result<()> {
    let addr = SocketAddr::from(([0, 0, 0, 0], 3000));
    let listener = TcpListener::bind(addr).await?;

    let app = Router::new()
        .get("/", index)
        .post("/user", create_user)
        .get("/user/:id", show_user)
        .get("/serialization", serialization)
        .post("/deserialization", deserialization)
        .post("/upload", upload);

    serve(listener, app).await
}
