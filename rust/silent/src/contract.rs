use serde_json::{Value, json};
use sha2::{Digest, Sha256};

pub fn ascii(value: &str, low: u8, high: u8) -> bool {
    value.len() == 8 && value.bytes().all(|c| (low..=high).contains(&c))
}

pub fn percent_decode(input: &str) -> Option<String> {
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

pub fn media(value: &str) -> String {
    value
        .split(';')
        .next()
        .unwrap_or("")
        .trim()
        .to_ascii_lowercase()
}

pub fn is_json(value: &str) -> bool {
    let m = media(value);
    m == "application/json"
        || m == "text/x-json"
        || m == "application/jsonrequest"
        || (m.contains('/') && m.ends_with("+json"))
}

pub fn valid_multipart(value: &str) -> bool {
    let Ok(m) = value.parse::<mime::Mime>() else {
        return false;
    };
    if m.essence_str() != "multipart/form-data" {
        return false;
    }
    let Some(b) = m.get_param("boundary") else {
        return false;
    };
    let b = b.as_str();
    !b.is_empty()
        && b.len() <= 70
        && !b.ends_with(' ')
        && b.bytes()
            .all(|c| c.is_ascii_alphanumeric() || b"'()+_,-./:=? ".contains(&c))
}

pub fn user(id: &str) -> Option<Value> {
    let decoded = percent_decode(id)?;
    ascii(&decoded, b'0', b'9').then(|| json!({"id": decoded}))
}

pub fn serialize(query: &str) -> Option<Value> {
    let mut pairs = form_urlencoded::parse(query.as_bytes());
    let (key, seed) = pairs.next()?;
    if key != "seed" || !ascii(&seed, b'a', b'z') || pairs.next().is_some() {
        return None;
    }
    Some(Value::Array(
        (0..100).map(|_| json!({"seed": seed})).collect(),
    ))
}

pub fn deserialize(bytes: &[u8]) -> Option<Value> {
    let body: Value = serde_json::from_slice(bytes).ok()?;
    let items = body.get("items")?.as_array()?;
    if items.len() != 100 {
        return None;
    }
    let mut checksum = 0u64;
    for item in items {
        let id = item.get("id")?.as_f64()?;
        if !id.is_finite() || id < 0.0 || id > 1_000_000.0 || id.fract() != 0.0 {
            return None;
        }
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
    pub fn new() -> Self {
        Self {
            hash: Sha256::new(),
            first: None,
            last: None,
        }
    }
    pub fn update(&mut self, data: &[u8]) {
        if let Some(first) = data.first() {
            if self.first.is_none() {
                self.first = Some(*first);
            }
            self.last = data.last().copied();
            self.hash.update(data);
        }
    }
    pub fn finish(self) -> Value {
        let checksum = format!("{:x}", self.hash.finalize());
        json!({"first_byte": self.first, "last_byte": self.last, "checksum": checksum})
    }
}

/// Parse a multipart/form-data body using multer and extract the single uploaded file.
/// Returns the file content bytes, or None if validation fails.
pub async fn parse_multipart(body: Vec<u8>, boundary: &str) -> Option<Vec<u8>> {
    use futures_util::stream;

    let boundary = boundary.to_string();
    let stream = stream::once(async move { Ok::<_, std::io::Error>(body) });
    let mut multipart = multer::Multipart::new(stream, boundary);

    let mut file_content: Option<Vec<u8>> = None;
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
            // filename="" means unselected, ignore
            if filename.as_deref() == Some("") {
                continue;
            }
            // Must have a filename (i.e., be an uploaded file)
            if filename.is_none() {
                return None; // text field named "file" - invalid
            }
            file_count += 1;
            if file_count > 1 {
                return None; // repeated file parts
            }
            let data = field.bytes().await.ok()?;
            file_content = Some(data.to_vec());
        }
        // Other fields are ignored
    }

    if file_count != 1 {
        return None;
    }
    file_content
}
