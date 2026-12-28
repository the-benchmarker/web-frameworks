//! SCENARIO.md v2 contract helpers shared by the route handlers.

use sha2::{Digest, Sha256};

pub const ITEM_COUNT: usize = 100;

/// An ID is exactly eight ASCII digits (leading zeros preserved).
pub fn valid_id(id: &str) -> bool {
    id.len() == 8 && id.bytes().all(|byte| byte.is_ascii_digit())
}

/// A seed is exactly eight lowercase ASCII letters.
fn valid_seed(seed: &str) -> bool {
    seed.len() == 8 && seed.bytes().all(|byte| byte.is_ascii_lowercase())
}

/// Strictly parse the `/serialization` query string: exactly one parameter
/// named `seed` (percent-encoded names count) with a valid value. Missing,
/// repeated, or extra parameters are rejected.
pub fn parse_seed_query(query: &str) -> Option<String> {
    let mut pairs = form_urlencoded::parse(query.as_bytes());
    let (name, seed) = pairs.next()?;
    if name != "seed" || !valid_seed(&seed) || pairs.next().is_some() {
        return None;
    }
    Some(seed.into_owned())
}

/// Whether a `Content-Type` value is a JSON media type accepted by
/// `/deserialization`: `application/json`, any `+json` structured syntax
/// suffix type, and the legacy `text/x-json` / `application/jsonrequest`
/// aliases. Parameters such as `charset=utf-8` are allowed.
pub fn is_json_content_type(raw: &str) -> bool {
    let essence = raw.split(';').next().unwrap_or("").trim();
    let essence = essence.to_ascii_lowercase();
    essence == "application/json"
        || essence == "text/x-json"
        || essence == "application/jsonrequest"
        || (essence.contains('/') && essence.ends_with("+json"))
}

/// The media type essence of a `Content-Type` value, lowercased.
pub fn media_essence(raw: &str) -> String {
    raw.split(';')
        .next()
        .unwrap_or("")
        .trim()
        .to_ascii_lowercase()
}

/// Validate a multipart boundary per RFC 2046 section 5.1.1.
pub fn valid_boundary(boundary: &str) -> bool {
    (1..=70).contains(&boundary.len())
        && !boundary.ends_with(' ')
        && boundary
            .bytes()
            .all(|byte| byte.is_ascii_alphanumeric() || b"'()+_,-./:=? ".contains(&byte))
}

/// Parse a `/deserialization` body: a JSON object with an `items` array of
/// exactly 100 objects, each with a numeric, integral `id` in 0..=1000000.
/// Returns the item count and the sum of all IDs.
pub fn deserialize_body(bytes: &[u8]) -> Option<(usize, u64)> {
    let body: serde_json::Value = serde_json::from_slice(bytes).ok()?;
    let items = body.get("items")?.as_array()?;
    if items.len() != ITEM_COUNT {
        return None;
    }
    let mut checksum = 0u64;
    for item in items {
        let id = item.get("id")?.as_f64()?;
        if !id.is_finite() || !(0.0..=1_000_000.0).contains(&id) || id.fract() != 0.0 {
            return None;
        }
        checksum += id as u64;
    }
    Some((ITEM_COUNT, checksum))
}

/// Streaming SHA-256 over an uploaded file, sampling the first and last bytes.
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
        if let Some(&first) = data.first() {
            self.first.get_or_insert(first);
            self.last = data.last().copied();
        }
        self.hash.update(data);
    }

    pub fn finish(self) -> (Option<u8>, Option<u8>, String) {
        (self.first, self.last, format!("{:x}", self.hash.finalize()))
    }
}

/// Render an optional byte sample as a JSON value.
pub fn byte_json(byte: Option<u8>) -> String {
    byte.map_or_else(|| "null".to_string(), |byte| byte.to_string())
}

/// Render the `/upload` response body.
pub fn upload_json(first_byte: Option<u8>, last_byte: Option<u8>, checksum: &str) -> String {
    format!(
        "{{\"first_byte\":{},\"last_byte\":{},\"checksum\":\"{checksum}\"}}",
        byte_json(first_byte),
        byte_json(last_byte)
    )
}

/// Parse a multipart body and return the single selected file's summary.
pub async fn parse_multipart(
    body: Vec<u8>,
    boundary: &str,
) -> Option<(Option<u8>, Option<u8>, String)> {
    use futures_util::stream;

    let stream = stream::once(async move { Ok::<_, std::io::Error>(body) });
    let mut multipart = multer::Multipart::new(stream, boundary.to_string());
    let mut file = None;
    let mut file_count = 0;

    loop {
        let field = match multipart.next_field().await {
            Ok(Some(field)) => field,
            Ok(None) => break,
            Err(_) => return None,
        };
        if field.name() != Some("file") {
            continue;
        }
        match field.file_name() {
            Some("") => continue,
            None => return None,
            Some(_) => {}
        }
        file_count += 1;
        if file_count > 1 {
            return None;
        }
        let mut hash = FileHash::new();
        let mut field = field;
        loop {
            match field.chunk().await {
                Ok(Some(chunk)) => hash.update(&chunk),
                Ok(None) => break,
                Err(_) => return None,
            }
        }
        file = Some(hash.finish());
    }

    if file_count == 1 { file } else { None }
}
