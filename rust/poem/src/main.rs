use bytes::Bytes;
use poem::http::StatusCode;
use poem::listener::TcpListener;
use poem::web::{Field, Multipart, Path};
use poem::{Error, Request, Response, Result, Route, Server, get, handler, post};
use serde_json::Value;
use sha2::{Digest, Sha256};
use tokio::io::AsyncReadExt;

const ITEM_COUNT: usize = 100;

fn bind_addr() -> String {
    let port = std::env::var("PORT")
        .ok()
        .and_then(|port| port.parse::<u16>().ok())
        .unwrap_or(3000);
    format!("0.0.0.0:{port}")
}

fn bad_request() -> Error {
    Error::from_status(StatusCode::BAD_REQUEST)
}

fn empty_response() -> Response {
    Response::builder().body(())
}

fn json_response(value: Value) -> Response {
    Response::builder()
        .content_type("application/json")
        .body(value.to_string())
}

#[handler]
async fn index() -> Response {
    empty_response()
}

#[handler]
async fn user_post() -> Response {
    empty_response()
}

#[handler]
async fn user(Path(id): Path<String>) -> Result<Response> {
    if id.len() == 8 && id.bytes().all(|b| b.is_ascii_digit()) {
        Ok(json_response(serde_json::json!({ "id": id })))
    } else {
        Err(bad_request())
    }
}

#[handler]
async fn serialization(req: &Request) -> Result<Response> {
    let query = req.uri().query().unwrap_or("");
    let pairs: Vec<(String, String)> = form_urlencoded::parse(query.as_bytes())
        .into_owned()
        .collect();
    if pairs.len() != 1 || pairs[0].0 != "seed" {
        return Err(bad_request());
    }
    let seed = &pairs[0].1;
    if seed.len() != 8 || !seed.bytes().all(|b| b.is_ascii_lowercase()) {
        return Err(bad_request());
    }
    Ok(json_response(Value::Array(vec![
        serde_json::json!({ "seed": seed });
        ITEM_COUNT
    ])))
}

#[handler]
async fn deserialization(req: &Request, body: Result<Bytes>) -> Result<Response> {
    let content_type = req.header("content-type").unwrap_or("");
    if !is_json_content_type(content_type) {
        return Err(Error::from_status(StatusCode::UNSUPPORTED_MEDIA_TYPE));
    }
    if req.uri().query().is_some_and(|query| !query.is_empty()) {
        return Err(bad_request());
    }
    let body = body.map_err(|_| bad_request())?;
    let value: Value = serde_json::from_slice(&body).map_err(|_| bad_request())?;
    match summarize(&value) {
        Some((count, checksum)) => Ok(json_response(serde_json::json!({
            "count": count,
            "checksum": checksum,
        }))),
        None => Err(bad_request()),
    }
}

fn is_json_content_type(content_type: &str) -> bool {
    let essence = content_type.split(';').next().unwrap_or("").trim();
    essence.eq_ignore_ascii_case("application/json")
        || essence.eq_ignore_ascii_case("text/x-json")
        || essence.eq_ignore_ascii_case("application/jsonrequest")
        || (essence.contains('/')
            && essence.len() > 5
            && essence[essence.len() - 5..].eq_ignore_ascii_case("+json"))
}

fn summarize(value: &Value) -> Option<(usize, u64)> {
    let items = value.as_object()?.get("items")?.as_array()?;
    if items.len() != ITEM_COUNT {
        return None;
    }
    let mut checksum = 0u64;
    for item in items {
        let id = item.as_object()?.get("id")?;
        let id = match id {
            Value::Number(n) => {
                if let Some(u) = n.as_u64() {
                    u
                } else if let Some(f) = n.as_f64() {
                    if f.fract() != 0.0 || !(0.0..=1_000_000.0).contains(&f) {
                        return None;
                    }
                    f as u64
                } else {
                    return None;
                }
            }
            _ => return None,
        };
        if id > 1_000_000 {
            return None;
        }
        checksum += id;
    }
    Some((ITEM_COUNT, checksum))
}

struct UploadSummary {
    first_byte: Option<u8>,
    last_byte: Option<u8>,
    checksum: String,
}

#[handler]
async fn upload(req: &Request, multipart: Result<Multipart>) -> Result<Response> {
    validate_upload_content_type(req.header("content-type").unwrap_or(""))?;
    let mut multipart = multipart.map_err(|_| bad_request())?;

    let mut file = None;
    while let Some(field) = multipart.next_field().await.map_err(|_| bad_request())? {
        let named_file = field.name() == Some("file");
        let filename = field.file_name().map(str::to_owned);
        if !named_file || filename.as_deref() == Some("") {
            // Ignore other form fields and unselected file inputs.
            drain(field).await?;
            continue;
        }
        if filename.is_none() {
            // A text part named `file` is not an uploaded file.
            return Err(bad_request());
        }
        if file.is_some() {
            return Err(bad_request());
        }
        file = Some(hash_field(field).await?);
    }

    let Some(summary) = file else {
        return Err(bad_request());
    };
    Ok(json_response(serde_json::json!({
        "first_byte": summary.first_byte,
        "last_byte": summary.last_byte,
        "checksum": summary.checksum,
    })))
}

/// Validates the `Content-Type` header of an upload request.
fn validate_upload_content_type(content_type: &str) -> Result<()> {
    let essence = content_type.split(';').next().unwrap_or("").trim();
    if !essence.eq_ignore_ascii_case("multipart/form-data") {
        return Err(Error::from_status(StatusCode::UNSUPPORTED_MEDIA_TYPE));
    }
    let Ok(content_type) = content_type.parse::<mime::Mime>() else {
        return Err(bad_request());
    };
    let Some(boundary) = content_type.get_param(mime::BOUNDARY) else {
        return Err(bad_request());
    };
    let boundary = boundary.as_str();
    // RFC 2046 section 5.1.1 applies to the boundary even when quoted.
    let allowed = |b: u8| b.is_ascii_alphanumeric() || b"'()+_,-./:=? ".contains(&b);
    if boundary.is_empty()
        || boundary.len() > 70
        || boundary.ends_with(' ')
        || !boundary.bytes().all(allowed)
    {
        return Err(bad_request());
    }
    Ok(())
}

/// Drains and discards a form field.
async fn drain(field: Field) -> Result<()> {
    let mut reader = field.into_async_read();
    tokio::io::copy(&mut reader, &mut tokio::io::sink())
        .await
        .map_err(|_| bad_request())?;
    Ok(())
}

/// Streams an uploaded file through a SHA-256 hash, sampling its first and
/// last bytes.
async fn hash_field(field: Field) -> Result<UploadSummary> {
    let mut reader = field.into_async_read();
    let mut hasher = Sha256::new();
    let mut first_byte = None;
    let mut last_byte = None;
    let mut buf = [0u8; 8192];
    loop {
        let n = reader.read(&mut buf).await.map_err(|_| bad_request())?;
        if n == 0 {
            break;
        }
        let chunk = &buf[..n];
        if first_byte.is_none() {
            first_byte = chunk.first().copied();
        }
        last_byte = chunk.last().copied();
        hasher.update(chunk);
    }
    Ok(UploadSummary {
        first_byte,
        last_byte,
        checksum: format!("{:x}", hasher.finalize()),
    })
}

#[tokio::main]
async fn main() -> std::io::Result<()> {
    let app = Route::new()
        .at("/", get(index))
        .at("/user/:id", get(user))
        .at("/user", post(user_post))
        .at("/serialization", get(serialization))
        .at("/deserialization", post(deserialization))
        .at("/upload", post(upload));

    Server::new(TcpListener::bind(bind_addr())).run(app).await
}
