//! the-benchmarker/web-frameworks v2 contract app on trillium-tokio.
//! See SCENARIO.md (v2 six-route scenario) for the contract.
//!
//! trillium-http already sends one `Date` header on every response and does not
//! log, compress, or redirect, so the runtime requirements need no extra
//! configuration. Request bodies are read fully (Content-Length or chunked)
//! before the media type is checked, and multipart bodies are decoded with
//! `multer`, trillium's de-facto multipart parser.

mod contract;

use serde::Serialize;
use sha2::{Digest, Sha256};
use trillium::{Conn, Status};
use trillium_router::{Router, RouterConnExt};

#[derive(Serialize)]
struct User<'a> {
    id: &'a str,
}

#[derive(Clone, Copy, Serialize)]
struct Seed<'a> {
    seed: &'a str,
}

fn main() {
    trillium_tokio::config()
        .with_host("0.0.0.0")
        .with_port(3000)
        .run(
            Router::new()
                .get("/", Status::Ok)
                .get("/user/:id", user)
                .post("/user", Status::Ok)
                .get("/serialization", serialization)
                .post("/deserialization", deserialization)
                .post("/upload", upload),
        );
}

/// Responds with a JSON body and the `application/json` content type.
fn json(conn: Conn, value: &impl Serialize) -> Conn {
    match serde_json::to_string(value) {
        Ok(body) => conn
            .with_status(Status::Ok)
            .with_response_header("content-type", "application/json")
            .with_body(body),
        Err(_) => conn.with_status(Status::InternalServerError),
    }
}

/// The request `Content-Type` header, owned so the connection can be reused.
fn content_type(conn: &Conn) -> Option<String> {
    conn.request_headers()
        .get("content-type")
        .and_then(|value| value.as_str())
        .map(str::to_owned)
}

async fn user(conn: Conn) -> Conn {
    let Some(id) = conn.param("id").and_then(contract::user_id) else {
        return conn.with_status(Status::BadRequest);
    };
    json(conn, &User { id: &id })
}

async fn serialization(conn: Conn) -> Conn {
    let Some(seed) = contract::serialization_seed(conn.querystring()) else {
        return conn.with_status(Status::BadRequest);
    };
    let items: Vec<Seed> = (0..100).map(|_| Seed { seed: &seed }).collect();
    json(conn, &items)
}

async fn deserialization(mut conn: Conn) -> Conn {
    let content_type = content_type(&conn);
    // The body is read before the media type is checked so that keep-alive
    // connections stay in sync; the type is still checked before parsing.
    let body = match conn.request_body().read_bytes().await {
        Ok(body) => body,
        Err(_) => return conn.with_status(Status::BadRequest),
    };
    let Some(content_type) = content_type else {
        return conn.with_status(Status::UnsupportedMediaType);
    };
    if !contract::is_json_media_type(&content_type) {
        return conn.with_status(Status::UnsupportedMediaType);
    }
    if !conn.querystring().is_empty() {
        return conn.with_status(Status::BadRequest);
    }
    let Some(summary) = contract::deserialize_summary(&body) else {
        return conn.with_status(Status::BadRequest);
    };
    json(conn, &summary)
}

async fn upload(mut conn: Conn) -> Conn {
    let content_type = content_type(&conn);
    let body = match conn.request_body().read_bytes().await {
        Ok(body) => body,
        Err(_) => return conn.with_status(Status::BadRequest),
    };
    let Some(content_type) = content_type else {
        return conn.with_status(Status::UnsupportedMediaType);
    };
    if !contract::media_type(&content_type).eq_ignore_ascii_case("multipart/form-data") {
        return conn.with_status(Status::UnsupportedMediaType);
    }
    let boundary = match multer::parse_boundary(&content_type) {
        Ok(boundary) if contract::valid_boundary(&boundary) => boundary,
        _ => return conn.with_status(Status::BadRequest),
    };

    let stream = futures_util::stream::iter([Ok::<_, std::convert::Infallible>(body)]);
    let mut form = multer::Multipart::new(stream, boundary);
    let mut file = None;
    loop {
        let mut part = match form.next_field().await {
            Ok(Some(part)) => part,
            Ok(None) => break,
            Err(_) => return conn.with_status(Status::BadRequest),
        };
        // An empty filename is an unselected file input; other fields are ignored.
        if part.name() != Some("file") || part.file_name() == Some("") {
            continue;
        }
        // A `file` part without a filename is a text field, and a second
        // uploaded file is a repeated part: both are rejected.
        if part.file_name().is_none() || file.is_some() {
            return conn.with_status(Status::BadRequest);
        }
        let (mut first_byte, mut last_byte, mut hash) = (None, None, Sha256::new());
        loop {
            match part.chunk().await {
                Ok(Some(chunk)) => {
                    if let Some(&first) = chunk.first() {
                        first_byte.get_or_insert(first);
                    }
                    if let Some(&last) = chunk.last() {
                        last_byte = Some(last);
                    }
                    hash.update(&chunk);
                }
                Ok(None) => break,
                Err(_) => return conn.with_status(Status::BadRequest),
            }
        }
        file = Some((first_byte, last_byte, hash));
    }

    let Some((first_byte, last_byte, hash)) = file else {
        return conn.with_status(Status::BadRequest);
    };
    json(
        conn,
        &contract::Upload {
            first_byte,
            last_byte,
            checksum: base16ct::lower::encode_string(&hash.finalize()),
        },
    )
}
