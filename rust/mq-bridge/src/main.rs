//! the-benchmarker/web-frameworks server for mq-bridge (Rust).
//!
//! Implements the v2 scenario (SCENARIO.md) on `0.0.0.0:3000`:
//!
//! | Method | Path                   | Response                                    |
//! |--------|------------------------|---------------------------------------------|
//! | GET    | `/`                    | 200, empty body                             |
//! | GET    | `/user/:id`            | `{"id":"00000042"}`                         |
//! | POST   | `/user`                | 200, empty body                             |
//! | GET    | `/serialization?seed=` | array of 100 `{"seed":"abcdefgh"}`          |
//! | POST   | `/deserialization`     | `{"count":100,"checksum":4950}`             |
//! | POST   | `/upload`              | first byte, last byte and SHA-256 of a file |
//!
//! mq-bridge's HTTP path filter is an exact match, so it can't express `/user/:id`.
//! A single catch-all `http -> response` route passes every request to `handle`,
//! which dispatches on the method and path. The route runs on the inline-response
//! fast path: one task per connection, without the route worker pipeline.

use std::fmt;
use std::marker::PhantomData;

use mq_bridge::endpoints::http::{HTTP_STATUS_CODE, HttpRequestExt};
use mq_bridge::models::{
    Endpoint, EndpointType, HttpConfig, HttpServerProtocol, MetadataMiddleware, Middleware,
};
use mq_bridge::{CanonicalMessage, Handled, HandlerError, Route};
use serde::de::{Deserializer, MapAccess, Visitor, value::MapAccessDeserializer};
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};

#[global_allocator]
static GLOBAL: mimalloc::MiMalloc = mimalloc::MiMalloc;

const USER_PREFIX: &str = "/user/";
const ITEM_COUNT: usize = 100;
const MAX_ID: f64 = 1_000_000.0;

const BAD_REQUEST: &str = "400";
const NOT_FOUND: &str = "404";
const UNSUPPORTED_MEDIA_TYPE: &str = "415";

/// The reply, or the status code of an error.
type Reply = Result<CanonicalMessage, &'static str>;

#[derive(Serialize)]
struct User<'a> {
    id: &'a str,
}

#[derive(Clone, Copy, Serialize)]
struct Seed<'a> {
    seed: &'a str,
}

#[derive(Serialize)]
struct Summary {
    count: usize,
    checksum: u64,
}

#[derive(Serialize)]
struct Upload {
    first_byte: Option<u8>,
    last_byte: Option<u8>,
    checksum: String,
}

#[derive(Deserialize)]
struct Items {
    items: Vec<Object<Item>>,
}

#[derive(Deserialize)]
struct Item {
    id: f64,
}

/// A `T` read from a JSON object. A derived struct alone would also accept an array.
struct Object<T>(T);

impl<'de, T: Deserialize<'de>> Deserialize<'de> for Object<T> {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        struct ObjectVisitor<T>(PhantomData<T>);

        impl<'de, T: Deserialize<'de>> Visitor<'de> for ObjectVisitor<T> {
            type Value = Object<T>;

            fn expecting(&self, f: &mut fmt::Formatter) -> fmt::Result {
                f.write_str("a JSON object")
            }

            fn visit_map<M: MapAccess<'de>>(self, map: M) -> Result<Self::Value, M::Error> {
                T::deserialize(MapAccessDeserializer::new(map)).map(Object)
            }
        }

        deserializer.deserialize_map(ObjectVisitor(PhantomData))
    }
}

fn empty() -> CanonicalMessage {
    // A fresh message, so no request metadata is echoed.
    CanonicalMessage::new(Vec::new(), None)
}

fn json(value: &impl Serialize) -> Reply {
    let reply = CanonicalMessage::from_type(value).map_err(|_| "500")?;
    Ok(reply.with_metadata_kv("content-type", "application/json"))
}

/// The `content-type` without its parameters, in lower case.
fn media_type(msg: &CanonicalMessage) -> String {
    let value = msg.get_metadata("content-type").unwrap_or("");
    let essence = value.split_once(';').map_or(value, |(essence, _)| essence);
    essence.trim().to_ascii_lowercase()
}

fn user(raw_id: &str) -> Reply {
    let id = percent_encoding::percent_decode_str(raw_id)
        .decode_utf8()
        .map_err(|_| BAD_REQUEST)?;
    if id.len() != 8 || !id.bytes().all(|b| b.is_ascii_digit()) {
        return Err(BAD_REQUEST);
    }
    json(&User { id: &id })
}

fn serialization(query: &str) -> Reply {
    let mut params = form_urlencoded::parse(query.as_bytes());
    let (Some((name, seed)), None) = (params.next(), params.next()) else {
        return Err(BAD_REQUEST);
    };
    if name != "seed" || seed.len() != 8 || !seed.bytes().all(|b| b.is_ascii_lowercase()) {
        return Err(BAD_REQUEST);
    }
    json(&[Seed { seed: &seed }; ITEM_COUNT].as_slice())
}

fn deserialization(msg: &CanonicalMessage) -> Reply {
    let media = media_type(msg);
    if !matches!(
        media.as_str(),
        "application/json" | "text/x-json" | "application/jsonrequest"
    ) && !media.ends_with("+json")
    {
        return Err(UNSUPPORTED_MEDIA_TYPE);
    }
    if !msg.http_query().is_empty() {
        return Err(BAD_REQUEST);
    }
    let Object(Items { items }) = msg.parse().map_err(|_| BAD_REQUEST)?;
    let valid = |id: f64| (0.0..=MAX_ID).contains(&id) && id.fract() == 0.0;
    if items.len() != ITEM_COUNT || !items.iter().all(|item| valid(item.0.id)) {
        return Err(BAD_REQUEST);
    }
    json(&Summary {
        count: items.len(),
        checksum: items.iter().map(|item| item.0.id as u64).sum(),
    })
}

/// Whether `boundary` follows RFC 2046: up to 70 of these characters, the last not a space.
fn is_boundary(boundary: &str) -> bool {
    let allowed = |b: u8| b.is_ascii_alphanumeric() || b"'()+_,-./:=? ".contains(&b);
    (1..=70).contains(&boundary.len()) && boundary.bytes().all(allowed) && !boundary.ends_with(' ')
}

async fn upload(msg: &CanonicalMessage) -> Reply {
    if media_type(msg) != "multipart/form-data" {
        return Err(UNSUPPORTED_MEDIA_TYPE);
    }
    let content_type = msg.get_metadata("content-type").unwrap_or("");
    let boundary = multer::parse_boundary(content_type).map_err(|_| BAD_REQUEST)?;
    if !is_boundary(&boundary) {
        return Err(BAD_REQUEST);
    }
    let body = Ok::<_, std::convert::Infallible>(msg.payload.clone());
    let mut form = multer::Multipart::new(futures_util::stream::iter([body]), boundary);

    let mut reply = None;
    while let Some(mut part) = form.next_field().await.map_err(|_| BAD_REQUEST)? {
        // An empty filename is a file input without a selected file.
        if part.name() != Some("file") || part.file_name() == Some("") {
            continue;
        }
        if part.file_name().is_none() || reply.is_some() {
            return Err(BAD_REQUEST);
        }
        let (mut first_byte, mut last_byte, mut hash) = (None, None, Sha256::new());
        while let Some(chunk) = part.chunk().await.map_err(|_| BAD_REQUEST)? {
            first_byte = first_byte.or(chunk.first().copied());
            last_byte = chunk.last().copied().or(last_byte);
            hash.update(&chunk);
        }
        reply = Some(Upload {
            first_byte,
            last_byte,
            checksum: base16ct::lower::encode_string(&hash.finalize()),
        });
    }
    json(&reply.ok_or(BAD_REQUEST)?)
}

async fn handle(msg: CanonicalMessage) -> Result<Handled, HandlerError> {
    let reply = match (msg.http_method(), msg.http_path()) {
        ("GET", "/") | ("POST", "/user") => Ok(empty()),
        ("GET", "/serialization") => serialization(msg.http_query()),
        ("POST", "/deserialization") => deserialization(&msg),
        ("POST", "/upload") => upload(&msg).await,
        ("GET", path) => match path.strip_prefix(USER_PREFIX) {
            Some(id) => user(id),
            None => Err(NOT_FOUND),
        },
        _ => Err(NOT_FOUND),
    };
    Ok(Handled::Publish(reply.unwrap_or_else(|status| {
        empty().with_metadata_kv(HTTP_STATUS_CODE, status)
    })))
}

#[tokio::main]
async fn main() -> mq_bridge::anyhow::Result<()> {
    let listen = std::env::var("MQB_LISTEN").unwrap_or_else(|_| "0.0.0.0:3000".to_string());

    // No method/path filter: every request reaches the handler, which routes it.
    let mut http = HttpConfig::new(listen).with_inline_response_fast_path(true);
    // The only request header the handler reads; no other becomes metadata.
    http.forward_headers = Some(vec!["content-type".to_string()]);
    http.server_protocol = HttpServerProtocol::Http1Only;
    http.concurrency_limit = Some(65_536);

    let input = Endpoint::new(EndpointType::Http(http));
    // Otherwise every reply carries a generated `correlation_id` header.
    let drop_correlation_id = MetadataMiddleware {
        remove: vec!["correlation_id".to_string()],
        ..Default::default()
    };
    let output = Endpoint::new_response().add_middleware(Middleware::Metadata(drop_correlation_id));

    let route = Route::new(input, output).with_handler(handle);
    let running = route.run("the-benchmarker").await?;
    running.join().await?;
    Ok(())
}
