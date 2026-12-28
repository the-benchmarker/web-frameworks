use axum::body::Bytes;
use axum::extract::{Multipart, Path};
use axum::http::{HeaderMap, StatusCode, Uri, header};
use axum::response::{IntoResponse, Response};
use pakem::prelude::*;
use serde::Serialize;
use serde_json::Value;
use sha2::{Digest, Sha256};

#[derive(Serialize)]
struct UserResponse {
    id: String,
}

#[derive(Serialize)]
struct SeedItem<'a> {
    seed: &'a str,
}

#[derive(Serialize)]
struct DeserializationResponse {
    count: usize,
    checksum: u64,
}

#[derive(Serialize)]
struct UploadResponse {
    first_byte: Option<u8>,
    last_byte: Option<u8>,
    checksum: String,
}

fn percent_decode(input: &str) -> Option<String> {
    let bytes = input.as_bytes();
    let mut out = Vec::with_capacity(bytes.len());
    let mut i = 0;
    while i < bytes.len() {
        match bytes[i] {
            b'%' => {
                if i + 2 >= bytes.len() {
                    return None;
                }
                let hi = (bytes[i + 1] as char).to_digit(16)?;
                let lo = (bytes[i + 2] as char).to_digit(16)?;
                out.push(((hi << 4) | lo) as u8);
                i += 3;
            }
            b'+' => {
                out.push(b' ');
                i += 1;
            }
            b => {
                out.push(b);
                i += 1;
            }
        }
    }
    String::from_utf8(out).ok()
}

fn is_json_media_type(ct: &str) -> bool {
    let essence = ct
        .split(';')
        .next()
        .unwrap_or("")
        .trim()
        .to_ascii_lowercase();
    essence == "application/json"
        || essence == "text/x-json"
        || essence == "application/jsonrequest"
        || (essence.contains('/') && essence.ends_with("+json"))
}

fn is_multipart_media_type(ct: &str) -> bool {
    let essence = ct
        .split(';')
        .next()
        .unwrap_or("")
        .trim()
        .to_ascii_lowercase();
    essence == "multipart/form-data"
}

fn validate_multipart_content_type(ct: &str) -> Result<(), StatusCode> {
    if !is_multipart_media_type(ct) {
        return Err(StatusCode::UNSUPPORTED_MEDIA_TYPE);
    }
    let content_type = ct
        .parse::<mime::Mime>()
        .map_err(|_| StatusCode::BAD_REQUEST)?;
    let boundary = content_type
        .get_param(mime::BOUNDARY)
        .ok_or(StatusCode::BAD_REQUEST)?
        .as_str();
    let allowed = |byte: u8| byte.is_ascii_alphanumeric() || b"'()+_,-./:=? ".contains(&byte);
    if boundary.is_empty()
        || boundary.len() > 70
        || boundary.ends_with(' ')
        || !boundary.bytes().all(allowed)
    {
        return Err(StatusCode::BAD_REQUEST);
    }
    Ok(())
}

fn parse_integral_id(val: &Value) -> Option<u64> {
    match val {
        Value::Number(n) => {
            if let Some(u) = n.as_u64() {
                (u <= 1_000_000).then_some(u)
            } else if let Some(i) = n.as_i64() {
                (0..=1_000_000).contains(&i).then_some(i as u64)
            } else if let Some(f) = n.as_f64() {
                if f.is_finite() && f >= 0.0 && f <= 1_000_000.0 && f.fract() == 0.0 {
                    Some(f as u64)
                } else {
                    None
                }
            } else {
                None
            }
        }
        _ => None,
    }
}

async fn user_by_id(Path(id): Path<String>) -> Response {
    if id.len() == 8 && id.bytes().all(|b| b.is_ascii_digit()) {
        (StatusCode::OK, Json(UserResponse { id })).into_response()
    } else {
        StatusCode::BAD_REQUEST.into_response()
    }
}

async fn serialization(uri: Uri) -> Response {
    let Some(raw_query) = uri.query() else {
        return StatusCode::BAD_REQUEST.into_response();
    };
    if raw_query.is_empty() || raw_query.contains('&') {
        return StatusCode::BAD_REQUEST.into_response();
    }
    let Some((raw_k, raw_v)) = raw_query.split_once('=') else {
        return StatusCode::BAD_REQUEST.into_response();
    };
    let Some(k) = percent_decode(raw_k) else {
        return StatusCode::BAD_REQUEST.into_response();
    };
    let Some(v) = percent_decode(raw_v) else {
        return StatusCode::BAD_REQUEST.into_response();
    };
    if k != "seed" || v.len() != 8 || !v.bytes().all(|b| b.is_ascii_lowercase()) {
        return StatusCode::BAD_REQUEST.into_response();
    }

    let items: Vec<SeedItem<'_>> = (0..100).map(|_| SeedItem { seed: &v }).collect();
    (StatusCode::OK, Json(items)).into_response()
}

async fn deserialization(uri: Uri, headers: HeaderMap, body: Bytes) -> Response {
    let Some(ct) = headers
        .get(header::CONTENT_TYPE)
        .and_then(|v| v.to_str().ok())
    else {
        return StatusCode::UNSUPPORTED_MEDIA_TYPE.into_response();
    };
    if !is_json_media_type(ct) {
        return StatusCode::UNSUPPORTED_MEDIA_TYPE.into_response();
    }
    if uri.query().is_some() {
        return StatusCode::BAD_REQUEST.into_response();
    }

    let Ok(val) = serde_json::from_slice::<Value>(&body) else {
        return StatusCode::BAD_REQUEST.into_response();
    };
    let Some(obj) = val.as_object() else {
        return StatusCode::BAD_REQUEST.into_response();
    };
    let Some(items) = obj.get("items").and_then(|v| v.as_array()) else {
        return StatusCode::BAD_REQUEST.into_response();
    };
    if items.len() != 100 {
        return StatusCode::BAD_REQUEST.into_response();
    }

    let mut checksum: u64 = 0;
    for item in items {
        let Some(item_obj) = item.as_object() else {
            return StatusCode::BAD_REQUEST.into_response();
        };
        let Some(id_val) = item_obj.get("id") else {
            return StatusCode::BAD_REQUEST.into_response();
        };
        let Some(id) = parse_integral_id(id_val) else {
            return StatusCode::BAD_REQUEST.into_response();
        };
        checksum += id;
    }

    (
        StatusCode::OK,
        Json(DeserializationResponse {
            count: 100,
            checksum,
        }),
    )
        .into_response()
}

async fn upload(headers: HeaderMap, req: axum::extract::Request) -> Response {
    let Some(ct) = headers
        .get(header::CONTENT_TYPE)
        .and_then(|v| v.to_str().ok())
    else {
        return StatusCode::UNSUPPORTED_MEDIA_TYPE.into_response();
    };
    if let Err(status) = validate_multipart_content_type(ct) {
        return status.into_response();
    }

    let Ok(mut multipart) =
        <Multipart as axum::extract::FromRequest<()>>::from_request(req, &()).await
    else {
        return StatusCode::BAD_REQUEST.into_response();
    };

    let mut file_count = 0usize;
    let mut first_byte: Option<u8> = None;
    let mut last_byte: Option<u8> = None;
    let mut hasher = Sha256::new();

    loop {
        match multipart.next_field().await {
            Ok(Some(mut field)) => {
                if field.name() != Some("file") {
                    continue;
                }
                match field.file_name() {
                    None => return StatusCode::BAD_REQUEST.into_response(),
                    Some("") => {
                        loop {
                            match field.chunk().await {
                                Ok(Some(_)) => {}
                                Ok(None) => break,
                                Err(_) => return StatusCode::BAD_REQUEST.into_response(),
                            }
                        }
                        continue;
                    }
                    Some(_) => {}
                }

                file_count += 1;
                if file_count > 1 {
                    return StatusCode::BAD_REQUEST.into_response();
                }

                loop {
                    match field.chunk().await {
                        Ok(Some(chunk)) => {
                            if !chunk.is_empty() {
                                if first_byte.is_none() {
                                    first_byte = Some(chunk[0]);
                                }
                                last_byte = Some(chunk[chunk.len() - 1]);
                                hasher.update(&chunk);
                            }
                        }
                        Ok(None) => break,
                        Err(_) => return StatusCode::BAD_REQUEST.into_response(),
                    }
                }
            }
            Ok(None) => break,
            Err(_) => return StatusCode::BAD_REQUEST.into_response(),
        }
    }

    if file_count != 1 {
        return StatusCode::BAD_REQUEST.into_response();
    }

    let digest = hasher.finalize();
    let mut checksum = String::with_capacity(64);
    for b in digest {
        use std::fmt::Write;
        let _ = write!(checksum, "{:02x}", b);
    }

    (
        StatusCode::OK,
        Json(UploadResponse {
            first_byte,
            last_byte,
            checksum,
        }),
    )
        .into_response()
}

#[tokio::main]
async fn main() {
    unsafe {
        std::env::set_var("DATABASE_URL", "sqlite::memory:");
        std::env::set_var("APP_ENV", "production");
    }

    let router = Router::new()
        .get("/", || async { "" })
        .get("/user/{id}", user_by_id)
        .post("/user", || async { "" })
        .get("/serialization", serialization)
        .post("/deserialization", deserialization)
        .post("/upload", upload);

    Application::new()
        .without_default_middleware()
        .with_web(router)
        .serve("0.0.0.0:3000")
        .await;
}
