use serde_json::Value;
use sha2::{Digest, Sha256};
use std::str::FromStr;
use summer_boot::http_types::Mime;
use summer_boot::{Request, Response, Result, StatusCode};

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

fn json_response(status: StatusCode, body: String) -> Response {
    let mut res = Response::new(status);
    res.set_content_type(Mime::from_str("application/json").unwrap());
    res.set_body(body);
    res
}

fn error_response(status: StatusCode) -> Response {
    Response::new(status)
}

fn extract_boundary(content_type: &str) -> Option<String> {
    for param in content_type.split(';') {
        let param = param.trim();
        if let Some((k, v)) = param.split_once('=') {
            if k.trim().eq_ignore_ascii_case("boundary") {
                let boundary = v.trim().trim_matches('"');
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
                Some("") => continue,
                None => return None,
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

#[summer_boot::main]
async fn main() {
    let mut app = summer_boot::new();
    app.at("/").get(index);
    app.at("/user/:id").get(get_user);
    app.at("/user").post(post_user);
    app.at("/serialization").get(serialization);
    app.at("/deserialization").post(deserialization);
    app.at("/upload").post(upload);

    let port = std::env::var("PORT")
        .ok()
        .and_then(|port| port.parse::<u16>().ok())
        .unwrap_or(3000);
    app.listen(format!("0.0.0.0:{port}")).await.expect("server");
}

#[summer_boot::get("/")]
pub async fn index(_req: Request<()>) -> Result {
    Ok(Response::new(StatusCode::Ok).into())
}

#[summer_boot::get("/user/:id")]
pub async fn get_user(req: Request<()>) -> Result {
    let raw_id = req.param("id").unwrap_or("");
    let Some(id) = percent_decode(raw_id) else {
        return Ok(error_response(StatusCode::BadRequest));
    };
    if id.len() == 8 && id.bytes().all(|b| b.is_ascii_digit()) {
        Ok(json_response(
            StatusCode::Ok,
            format!("{{\"id\":\"{}\"}}", id),
        ))
    } else {
        Ok(error_response(StatusCode::BadRequest))
    }
}

#[summer_boot::post("/user")]
pub async fn post_user(_req: Request<()>) -> Result {
    Ok(Response::new(StatusCode::Ok).into())
}

#[summer_boot::get("/serialization")]
pub async fn serialization(req: Request<()>) -> Result {
    let url = req.url();
    let query = url.query().unwrap_or("");
    if query.is_empty() {
        return Ok(error_response(StatusCode::BadRequest));
    }

    let mut parts = query.split('&');
    let Some(first) = parts.next() else {
        return Ok(error_response(StatusCode::BadRequest));
    };
    if parts.next().is_some() {
        return Ok(error_response(StatusCode::BadRequest));
    }
    let Some((raw_k, raw_v)) = first.split_once('=') else {
        return Ok(error_response(StatusCode::BadRequest));
    };
    let Some(k) = percent_decode(raw_k) else {
        return Ok(error_response(StatusCode::BadRequest));
    };
    let Some(v) = percent_decode(raw_v) else {
        return Ok(error_response(StatusCode::BadRequest));
    };
    if k != "seed" || v.len() != 8 || !v.bytes().all(|b| b.is_ascii_lowercase()) {
        return Ok(error_response(StatusCode::BadRequest));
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
    Ok(json_response(StatusCode::Ok, body))
}

#[summer_boot::post("/deserialization")]
pub async fn deserialization(mut req: Request<()>) -> Result {
    let ct = req
        .content_type()
        .map(|m| m.to_string())
        .unwrap_or_default();
    if !is_json_media_type(&ct) {
        return Ok(error_response(StatusCode::UnsupportedMediaType));
    }
    let url = req.url();
    if url.query().is_some_and(|q| !q.is_empty()) {
        return Ok(error_response(StatusCode::BadRequest));
    }

    let body = match req.body_bytes().await {
        Ok(b) => b,
        Err(_) => return Ok(error_response(StatusCode::BadRequest)),
    };
    let Ok(val) = serde_json::from_slice::<Value>(&body) else {
        return Ok(error_response(StatusCode::BadRequest));
    };
    let Some(obj) = val.as_object() else {
        return Ok(error_response(StatusCode::BadRequest));
    };
    let Some(items) = obj.get("items").and_then(|v| v.as_array()) else {
        return Ok(error_response(StatusCode::BadRequest));
    };
    if items.len() != ITEM_COUNT {
        return Ok(error_response(StatusCode::BadRequest));
    }

    let mut checksum: u64 = 0;
    for item in items {
        let Some(item_obj) = item.as_object() else {
            return Ok(error_response(StatusCode::BadRequest));
        };
        let Some(id_val) = item_obj.get("id") else {
            return Ok(error_response(StatusCode::BadRequest));
        };
        let Some(id) = parse_integral_id(id_val) else {
            return Ok(error_response(StatusCode::BadRequest));
        };
        checksum += id;
    }

    Ok(json_response(
        StatusCode::Ok,
        format!("{{\"count\":{},\"checksum\":{}}}", ITEM_COUNT, checksum),
    ))
}

#[summer_boot::post("/upload")]
pub async fn upload(mut req: Request<()>) -> Result {
    let ct = req
        .content_type()
        .map(|m| m.to_string())
        .unwrap_or_default();
    if !is_multipart_media_type(&ct) {
        return Ok(error_response(StatusCode::UnsupportedMediaType));
    }
    let Some(boundary) = extract_boundary(&ct) else {
        return Ok(error_response(StatusCode::BadRequest));
    };

    let body = match req.body_bytes().await {
        Ok(b) => b,
        Err(_) => return Ok(error_response(StatusCode::BadRequest)),
    };
    let Some((first_byte, last_byte, checksum)) = parse_multipart(body, &boundary).await else {
        return Ok(error_response(StatusCode::BadRequest));
    };

    let first_json = first_byte.map_or("null".to_string(), |b| b.to_string());
    let last_json = last_byte.map_or("null".to_string(), |b| b.to_string());
    Ok(json_response(
        StatusCode::Ok,
        format!(
            "{{\"first_byte\":{},\"last_byte\":{},\"checksum\":\"{}\"}}",
            first_json, last_json, checksum
        ),
    ))
}
