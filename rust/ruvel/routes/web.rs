use ruvel::{http::Response, routing::Router};
use serde_json::Value;
use sha2::{Digest, Sha256};

const ITEM_COUNT: usize = 100;
const MAX_ID: u64 = 1_000_000;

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

fn parse_integral_id(val: &Value) -> Option<u64> {
    match val {
        Value::Number(n) => {
            if let Some(u) = n.as_u64() {
                (u <= MAX_ID).then_some(u)
            } else if let Some(i) = n.as_i64() {
                (0..=MAX_ID as i64).contains(&i).then_some(i as u64)
            } else if let Some(f) = n.as_f64() {
                if f.is_finite() && f >= 0.0 && f <= MAX_ID as f64 && f.fract() == 0.0 {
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

fn extract_boundary(content_type: &str) -> Option<String> {
    for param in content_type.split(';') {
        let param = param.trim();
        if let Some((k, v)) = param.split_once('=') {
            if k.trim().eq_ignore_ascii_case("boundary") {
                let boundary = v.trim().trim_matches('"');
                // Validate boundary per RFC 2046
                if boundary.is_empty()
                    || boundary.len() > 70
                    || boundary.ends_with(' ')
                    || !boundary
                        .bytes()
                        .all(|b| b.is_ascii_alphanumeric() || b"'()+_,-./:=? ".contains(&b))
                {
                    return None;
                }
                return Some(boundary.to_string());
            }
        }
    }
    None
}

/// Parse a multipart/form-data body using multer and extract the uploaded file named "file".
/// Returns (first_byte, last_byte, sha256_hex) or None on any validation error.
async fn parse_multipart(
    body: Vec<u8>,
    boundary: &str,
) -> Option<(Option<u8>, Option<u8>, String)> {
    use futures_util::stream;

    let boundary = boundary.to_string();
    let stream = stream::once(async move { Ok::<_, std::io::Error>(body) });
    let mut multipart = multer::Multipart::new(stream, boundary);

    let mut file_data: Option<Vec<u8>> = None;
    let mut file_count = 0;

    loop {
        let field = match multipart.next_field().await {
            Ok(Some(field)) => field,
            Ok(None) => break,
            Err(_) => return None,
        };
        let name = field.name().unwrap_or("").to_string();
        let filename = field.file_name().map(|s| s.to_string());

        if name == "file" {
            match filename.as_deref() {
                Some("") => {
                    // Unselected file input, ignore
                    continue;
                }
                None => {
                    // Text field named "file", not a file upload
                    return None;
                }
                Some(_) => {
                    file_count += 1;
                    if file_count > 1 {
                        return None;
                    }
                    let data = field.bytes().await.ok()?;
                    file_data = Some(data.to_vec());
                }
            }
        }
        // Other fields are ignored
    }

    if file_count != 1 {
        return None;
    }

    let data = file_data?;
    let first_byte = data.first().copied();
    let last_byte = data.last().copied();
    let hash = Sha256::digest(&data);
    let checksum = hash.iter().map(|b| format!("{:02x}", b)).collect();
    Some((first_byte, last_byte, checksum))
}

pub fn routes(router: &mut Router) {
    router.get("/", |_req| async move { Response::ok() });

    router.post("/user", |_req| async move { Response::ok() });

    router.get("/user/{id}", |req| async move {
        let raw_id = req.param("id").unwrap_or_default();
        let Some(id) = percent_decode(raw_id) else {
            return Response::bad_request();
        };
        if id.len() == 8 && id.bytes().all(|b| b.is_ascii_digit()) {
            Response::ok().json(format!("{{\"id\":\"{}\"}}", id))
        } else {
            Response::bad_request()
        }
    });

    router.get("/serialization", |req| async move {
        let query = req.query.as_ref();
        if query.is_empty() {
            return Response::bad_request();
        }

        // Strict single-query validation: exactly one param named "seed"
        let mut parts = query.split('&');
        let Some(first) = parts.next() else {
            return Response::bad_request();
        };
        if parts.next().is_some() {
            return Response::bad_request();
        }
        let Some((raw_k, raw_v)) = first.split_once('=') else {
            return Response::bad_request();
        };
        let Some(k) = percent_decode(raw_k) else {
            return Response::bad_request();
        };
        let Some(v) = percent_decode(raw_v) else {
            return Response::bad_request();
        };
        if k != "seed" || v.len() != 8 || !v.bytes().all(|b| b.is_ascii_lowercase()) {
            return Response::bad_request();
        }

        let mut body = String::with_capacity(2 + ITEM_COUNT * (14 + v.len()));
        body.push('[');
        for i in 0..ITEM_COUNT {
            if i > 0 {
                body.push(',');
            }
            body.push_str("{\"seed\":\"");
            body.push_str(&v);
            body.push_str("\"}");
        }
        body.push(']');
        Response::ok().json(body)
    });

    router.post("/deserialization", |req| async move {
        let ct = req.header("Content-Type").unwrap_or("");
        if !is_json_media_type(ct) {
            return Response::from_code(415).unwrap_or_else(Response::bad_request);
        }
        if !req.query.is_empty() {
            return Response::bad_request();
        }

        let Ok(val) = serde_json::from_slice::<Value>(&req.body) else {
            return Response::bad_request();
        };
        let Some(obj) = val.as_object() else {
            return Response::bad_request();
        };
        let Some(items) = obj.get("items").and_then(|v| v.as_array()) else {
            return Response::bad_request();
        };
        if items.len() != ITEM_COUNT {
            return Response::bad_request();
        }

        let mut checksum: u64 = 0;
        for item in items {
            let Some(item_obj) = item.as_object() else {
                return Response::bad_request();
            };
            let Some(id_val) = item_obj.get("id") else {
                return Response::bad_request();
            };
            let Some(id) = parse_integral_id(id_val) else {
                return Response::bad_request();
            };
            checksum += id;
        }

        Response::ok().json(format!(
            "{{\"count\":{},\"checksum\":{}}}",
            ITEM_COUNT, checksum
        ))
    });

    router.post("/upload", |req| async move {
        let ct = req.header("Content-Type").unwrap_or("");
        if !is_multipart_media_type(ct) {
            return Response::from_code(415).unwrap_or_else(Response::bad_request);
        }
        let Some(boundary) = extract_boundary(ct) else {
            return Response::bad_request();
        };
        let Some((first_byte, last_byte, checksum)) =
            parse_multipart(req.body.clone(), &boundary).await
        else {
            return Response::bad_request();
        };

        let first_json = first_byte.map_or("null".to_string(), |b| b.to_string());
        let last_json = last_byte.map_or("null".to_string(), |b| b.to_string());
        Response::ok().json(format!(
            "{{\"first_byte\":{},\"last_byte\":{},\"checksum\":\"{}\"}}",
            first_json, last_json, checksum
        ))
    });
}
