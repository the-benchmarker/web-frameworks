use potato::serde::Deserialize;
use potato::serde_json::Number;
use potato::utils::string::StringExt;
use potato::{HttpRequest, HttpResponse};
use sha2::{Digest, Sha256};

fn code(status: u16) -> HttpResponse {
    let mut r = HttpResponse::empty();
    r.http_code = status;
    r
}

/// Adds the Date header required by SCENARIO.md on every successful response.
/// Ultraspeed mode disables default headers, so we set it explicitly.
fn with_date(mut r: HttpResponse) -> HttpResponse {
    let date = httpdate::fmt_http_date(std::time::SystemTime::now());
    r.add_header("Date".into(), date.into());
    r
}

/// ultraspeed 模式响应不带默认头，JSON 响应需显式补 Content-Type
fn json(mut r: HttpResponse) -> HttpResponse {
    r.add_header("Content-Type".into(), "application/json".into());
    with_date(r)
}

#[potato::http_get("/")]
fn index() -> HttpResponse {
    with_date(HttpResponse::empty())
}

#[potato::http_post("/user")]
fn create_user() -> HttpResponse {
    with_date(HttpResponse::empty())
}

#[potato::http_get("/user/{id}")]
fn get_user(id: String) -> HttpResponse {
    if id.len() == 8 && id.bytes().all(|b| b.is_ascii_digit()) {
        json(HttpResponse::json(format!(r#"{{"id":"{id}"}}"#)))
    } else {
        code(400)
    }
}

/// 恰好一个名为 seed 的查询参数（原始串切分，识别框架折叠前的重复名），
/// 值为解码后恰好八个小写 ASCII 字母
#[potato::http_get("/serialization")]
fn serialization(req: &mut HttpRequest) -> HttpResponse {
    let Some(q) = req.raw_query() else {
        return code(400);
    };
    let mut parts = q.split('&');
    let Some((name, value)) = parts.next().and_then(|s| s.split_once('=')) else {
        return code(400);
    };
    if parts.next().is_some() || name.url_decode() != "seed" {
        return code(400);
    }
    let seed = value.url_decode();
    if seed.len() != 8 || !seed.bytes().all(|b| b.is_ascii_lowercase()) {
        return code(400);
    }
    let mut body = String::with_capacity(2 + 100 * (14 + seed.len()));
    body.push('[');
    for _ in 0..100 {
        body.push_str(r#"{"seed":""#);
        body.push_str(&seed);
        body.push_str("\"},");
    }
    body.pop();
    body.push(']');
    json(HttpResponse::json(body))
}

#[derive(Deserialize)]
struct Payload {
    items: Vec<Item>,
}

#[derive(Deserialize)]
struct Item {
    id: Id,
}

/// 整数值 id：2、2.0、2e0 均合法，字符串/布尔/null/小数非法
#[derive(Deserialize)]
#[serde(try_from = "Number")]
struct Id(u64);

impl TryFrom<Number> for Id {
    type Error = &'static str;

    fn try_from(n: Number) -> Result<Self, &'static str> {
        let v = match n.as_u64() {
            Some(v) => v,
            None => {
                let v = n.as_f64().ok_or("id")?;
                if !(0.0..=1_000_000.0).contains(&v) || v.fract() != 0.0 {
                    return Err("id");
                }
                v as u64
            }
        };
        if v <= 1_000_000 { Ok(Id(v)) } else { Err("id") }
    }
}

fn is_json(content_type: Option<&str>) -> bool {
    content_type
        .and_then(|ct| ct.split(';').next())
        .is_some_and(|m| {
            let m = m.trim().to_ascii_lowercase();
            matches!(
                m.as_str(),
                "application/json" | "text/x-json" | "application/jsonrequest"
            ) || m.ends_with("+json")
        })
}

#[potato::http_post("/deserialization")]
fn deserialization(req: &mut HttpRequest) -> HttpResponse {
    if !is_json(req.get_header("Content-Type")) {
        return code(415);
    }
    if req.raw_query().is_some_and(|q| !q.is_empty()) {
        return code(400);
    }
    let Ok(payload) = potato::serde_json::from_slice::<Payload>(&req.body) else {
        return code(400);
    };
    if payload.items.len() != 100 {
        return code(400);
    }
    let checksum: u64 = payload.items.iter().map(|i| i.id.0).sum();
    json(HttpResponse::json(format!(
        r#"{{"count":100,"checksum":{checksum}}}"#
    )))
}

#[potato::http_post("/upload")]
fn upload(req: &mut HttpRequest) -> HttpResponse {
    let is_multipart = req
        .get_header("Content-Type")
        .and_then(|ct| ct.split(';').next())
        .is_some_and(|m| m.trim().eq_ignore_ascii_case("multipart/form-data"));
    if !is_multipart {
        return code(415);
    }
    // filename="" 未选中输入不计入重复，可忽略；其余与 file 同名文本部件
    // 或重复上传均判 400
    let unselected = req
        .body_unselected_files
        .iter()
        .any(|n| n.as_str() == "file");
    if req.body_malformed_multipart
        || !req.body_dup_files.is_empty()
        || (req.body_pairs.contains_key("file") && !unselected)
    {
        return code(400);
    }
    let Some(file) = req.body_files.get("file") else {
        return code(400);
    };
    let data = &file.data[..];
    let hex: String = Sha256::digest(data)
        .iter()
        .map(|b| format!("{b:02x}"))
        .collect();
    json(HttpResponse::json(format!(
        r#"{{"first_byte":{},"last_byte":{},"checksum":"{hex}"}}"#,
        data.first().map_or("null".to_owned(), |b| b.to_string()),
        data.last().map_or("null".to_owned(), |b| b.to_string()),
    )))
}

#[tokio::main]
async fn main() {
    potato::ServerConfig::set_ultraspeed(true);
    let mut server = potato::HttpServer::new("0.0.0.0:3000");
    server
        .configure(|ctx| {
            ctx.use_handlers();
            ctx.set_disable_compress(true);
        })
        .expect("configure server");
    _ = server.serve_http().await;
}
