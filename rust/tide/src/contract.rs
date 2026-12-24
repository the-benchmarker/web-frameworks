use sha2::{Digest, Sha256};
use serde_json::{json, Value};

pub fn ascii(value: &str, low: u8, high: u8) -> bool {
    value.len() == 8 && value.bytes().all(|c| (low..=high).contains(&c))
}

pub fn media(value: &str) -> String {
    value.split(';').next().unwrap_or("").trim().to_ascii_lowercase()
}

pub fn is_json(value: &str) -> bool {
    let m = media(value);
    m == "application/json" || m == "text/x-json" || m == "application/jsonrequest"
        || (m.contains('/') && m.ends_with("+json"))
}

pub fn valid_multipart(value: &str) -> bool {
    let Ok(m) = value.parse::<mime::Mime>() else { return false };
    if m.essence_str() != "multipart/form-data" { return false; }
    let Some(b) = m.get_param("boundary") else { return false };
    let b = b.as_str();
    !b.is_empty() && b.len() <= 70 && !b.ends_with(' ')
        && b.bytes().all(|c| c.is_ascii_alphanumeric() || b"'()+_,-./:=? ".contains(&c))
}

pub fn user(id: &str) -> Option<Value> {
    ascii(id, b'0', b'9').then(|| json!({"id": id}))
}

pub fn serialize(query: &str) -> Option<Value> {
    let mut pairs = form_urlencoded::parse(query.as_bytes());
    let (key, seed) = pairs.next()?;
    if key != "seed" || !ascii(&seed, b'a', b'z') || pairs.next().is_some() { return None; }
    Some(Value::Array((0..100).map(|_| json!({"seed": seed})).collect()))
}

pub fn deserialize(bytes: &[u8]) -> Option<Value> {
    let body: Value = serde_json::from_slice(bytes).ok()?;
    let items = body.get("items")?.as_array()?;
    if items.len() != 100 { return None; }
    let mut checksum = 0u64;
    for item in items {
        let id = item.get("id")?.as_f64()?;
        if !id.is_finite() || id < 0.0 || id > 1_000_000.0 || id.fract() != 0.0 { return None; }
        checksum += id as u64;
    }
    Some(json!({"count": 100, "checksum": checksum}))
}

pub struct FileHash {
    hash: Sha256,
    first: Option<u8>,
    last: Option<u8>,
}

impl FileHash {
    pub fn new() -> Self { Self { hash: Sha256::new(), first: None, last: None } }
    pub fn update(&mut self, data: &[u8]) {
        if let Some(first) = data.first() {
            if self.first.is_none() { self.first = Some(*first); }
            self.last = data.last().copied();
            self.hash.update(data);
        }
    }
    pub fn finish(self) -> Value {
        let checksum = format!("{:x}", self.hash.finalize());
        json!({"first_byte": self.first, "last_byte": self.last, "checksum": checksum})
    }
}

// Used by servers that expose a request body without a multipart extractor.
pub async fn upload(content_type: &str, body: Vec<u8>) -> (u16, Option<Value>) {
    if media(content_type) != "multipart/form-data" { return (415, None); }
    if !valid_multipart(content_type) { return (400, None); }
    let Ok(boundary) = multer::parse_boundary(content_type) else { return (400, None) };
    let stream = futures_util::stream::once(async move {
        Ok::<_, std::io::Error>(bytes::Bytes::from(body))
    });
    let mut multipart = multer::Multipart::new(stream, boundary);
    let mut result = None;
    loop {
        let field = match multipart.next_field().await {
            Ok(Some(field)) => field,
            Ok(None) => break,
            Err(_) => return (400, None),
        };
        if field.name() != Some("file") { continue; }
        match field.file_name() {
            Some("") => continue,
            None => return (400, None),
            Some(_) => (),
        }
        if result.is_some() { return (400, None); }
        let mut field = field;
        let mut hash = FileHash::new();
        loop {
            match field.chunk().await {
                Ok(Some(chunk)) => hash.update(&chunk),
                Ok(None) => break,
                Err(_) => return (400, None),
            }
        }
        result = Some(hash.finish());
    }
    if result.is_some() { (200, result) } else { (400, None) }
}
