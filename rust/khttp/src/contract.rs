//! SCENARIO.md v2 contract logic shared by all six routes.
//!
//! The functions here are pure: they validate request data and build response
//! bodies without touching the framework's request/response types.

use sha2::{Digest, Sha256};

pub const ITEM_COUNT: usize = 100;
pub const MAX_ID: u64 = 1_000_000;

/// Percent-decode a URI component. Returns `None` on an invalid `%` sequence
/// or non-UTF-8 output. `plus_as_space` follows form-urlencoding query
/// semantics; path segments keep `+` literal.
fn percent_decode(input: &str, plus_as_space: bool) -> Option<String> {
    fn hex_value(byte: u8) -> Option<u8> {
        match byte {
            b'0'..=b'9' => Some(byte - b'0'),
            b'a'..=b'f' => Some(byte - b'a' + 10),
            b'A'..=b'F' => Some(byte - b'A' + 10),
            _ => None,
        }
    }

    let bytes = input.as_bytes();
    let mut out = Vec::with_capacity(bytes.len());
    let mut i = 0;
    while i < bytes.len() {
        match bytes[i] {
            b'%' => {
                let high = hex_value(*bytes.get(i + 1)?)?;
                let low = hex_value(*bytes.get(i + 2)?)?;
                out.push(high << 4 | low);
                i += 3;
            }
            b'+' if plus_as_space => {
                out.push(b' ');
                i += 1;
            }
            byte => {
                out.push(byte);
                i += 1;
            }
        }
    }
    String::from_utf8(out).ok()
}

/// Read and validate the `/user/{id}` route parameter: percent-decode it, then
/// require exactly eight ASCII digits (leading zeros preserved).
pub fn user_id_from_path(raw: &str) -> Option<String> {
    let id = percent_decode(raw, false)?;
    (id.len() == 8 && id.bytes().all(|byte| byte.is_ascii_digit())).then_some(id)
}

/// `{"id":"00000042"}` — the id is validated ASCII digits, so no escaping.
pub fn user_json(id: &str) -> String {
    format!("{{\"id\":\"{id}\"}}")
}

/// Strictly parse the `/serialization` query string: exactly one parameter
/// named `seed` holding exactly eight lowercase ASCII letters. Repeated names
/// (including percent-encoded ones), extra parameters, and invalid values are
/// rejected. Empty segments between `&` separators are ignored, matching
/// form-urlencoding semantics.
pub fn parse_seed_query(query: &str) -> Option<String> {
    let mut seed = None;
    for pair in query.split('&') {
        if pair.is_empty() {
            continue;
        }
        let (name, value) = match pair.split_once('=') {
            Some((name, value)) => (name, value),
            None => (pair, ""),
        };
        let name = percent_decode(name, true)?;
        let value = percent_decode(value, true)?;
        if name != "seed" || seed.is_some() {
            return None;
        }
        seed = Some(value);
    }
    let seed = seed?;
    (seed.len() == 8 && seed.bytes().all(|byte| byte.is_ascii_lowercase())).then_some(seed)
}

/// Build the `/serialization` response: an array of exactly 100
/// `{"seed":"..."}` objects. The seed is validated `[a-z]{8}` so no escaping
/// is needed.
pub fn serialization_json(seed: &str) -> String {
    let mut out = String::with_capacity(2 + ITEM_COUNT * (13 + seed.len()) + (ITEM_COUNT - 1));
    out.push('[');
    for index in 0..ITEM_COUNT {
        if index > 0 {
            out.push(',');
        }
        out.push_str("{\"seed\":\"");
        out.push_str(seed);
        out.push_str("\"}");
    }
    out.push(']');
    out
}

/// Accept `application/json`, `+json` structured syntax suffix media types,
/// and the legacy aliases `text/x-json` / `application/jsonrequest`, with or
/// without parameters such as `charset=utf-8`.
pub fn is_json_content_type(content_type: &str) -> bool {
    let essence = content_type
        .split(';')
        .next()
        .unwrap_or("")
        .trim()
        .to_ascii_lowercase();
    if matches!(
        essence.as_str(),
        "application/json" | "text/x-json" | "application/jsonrequest"
    ) {
        return true;
    }
    essence.contains('/') && essence.ends_with("+json")
}

/// Why a request media type was rejected.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MediaTypeError {
    /// Missing or unsupported media type: respond 415.
    Unsupported,
    /// Recognized media type with a missing or invalid parameter: respond 400.
    BadRequest,
}

/// Validate the `/upload` Content-Type and extract the multipart boundary.
/// RFC 2046 section 5.1.1 boundary characters only; quoted parameter values
/// are unquoted first but may not smuggle in invalid characters.
pub fn multipart_boundary(content_type: &str) -> Result<String, MediaTypeError> {
    let mut parts = content_type.split(';');
    let essence = parts.next().unwrap_or("").trim();
    if !essence.eq_ignore_ascii_case("multipart/form-data") {
        return Err(MediaTypeError::Unsupported);
    }
    for parameter in parts {
        let Some((name, value)) = parameter.split_once('=') else {
            continue;
        };
        if !name.trim().eq_ignore_ascii_case("boundary") {
            continue;
        }
        let value = value.trim();
        let boundary = if value.len() >= 2 && value.starts_with('"') && value.ends_with('"') {
            &value[1..value.len() - 1]
        } else {
            value
        };
        return validate_boundary(boundary).map(str::to_owned);
    }
    Err(MediaTypeError::BadRequest)
}

fn validate_boundary(boundary: &str) -> Result<&str, MediaTypeError> {
    // RFC 2046 section 5.1.1: bchars = bcharsnospace + " ", no trailing space.
    let allowed = |byte: u8| byte.is_ascii_alphanumeric() || b"'()+_,-./:=? ".contains(&byte);
    if boundary.is_empty()
        || boundary.len() > 70
        || boundary.ends_with(' ')
        || !boundary.bytes().all(allowed)
    {
        return Err(MediaTypeError::BadRequest);
    }
    Ok(boundary)
}

/// Validate the `/deserialization` body: a JSON object with an `items` array
/// of exactly 100 objects, each holding a numeric, integral `id` between 0 and
/// 1000000 inclusive. Returns `(count, checksum)`.
pub fn deserialize_summary(body: &[u8]) -> Option<(u64, u64)> {
    let value: serde_json::Value = serde_json::from_slice(body).ok()?;
    let items = value.get("items")?.as_array()?;
    if items.len() != ITEM_COUNT {
        return None;
    }
    let mut checksum = 0u64;
    for item in items {
        let id = match item.get("id")? {
            serde_json::Value::Number(number) => {
                if let Some(unsigned) = number.as_u64() {
                    unsigned
                } else if let Some(signed) = number.as_i64() {
                    if signed < 0 {
                        return None;
                    }
                    signed as u64
                } else if let Some(float) = number.as_f64() {
                    if !float.is_finite()
                        || float.fract() != 0.0
                        || !(0.0..=MAX_ID as f64).contains(&float)
                    {
                        return None;
                    }
                    float as u64
                } else {
                    return None;
                }
            }
            _ => return None,
        };
        if id > MAX_ID {
            return None;
        }
        checksum += id;
    }
    Some((ITEM_COUNT as u64, checksum))
}

/// `{"count":100,"checksum":4950}`
pub fn summary_json(count: u64, checksum: u64) -> String {
    format!("{{\"count\":{count},\"checksum\":{checksum}}}")
}

/// Description of the single uploaded file, as returned by `/upload`.
pub struct UploadSummary {
    pub first_byte: Option<u8>,
    pub last_byte: Option<u8>,
    pub checksum: String,
}

fn sha256_hex(data: &[u8]) -> String {
    format!("{:x}", Sha256::digest(data))
}

fn find_subslice(haystack: &[u8], needle: &[u8]) -> Option<usize> {
    haystack
        .windows(needle.len())
        .position(|window| window == needle)
}

/// Find the next part delimiter: `\r\n--boundary` followed by `\r\n` (another
/// part) or `--` (the close delimiter). Returns the index of the `\r\n`.
fn find_next_delimiter(body: &[u8], from: usize, delimiter: &[u8]) -> Option<usize> {
    let mut needle = Vec::with_capacity(delimiter.len() + 2);
    needle.extend_from_slice(b"\r\n");
    needle.extend_from_slice(delimiter);
    let mut pos = from;
    while let Some(relative) = find_subslice(&body[pos..], &needle) {
        let index = pos + relative;
        let after = index + needle.len();
        if body[after..].starts_with(b"\r\n") || body[after..].starts_with(b"--") {
            return Some(index);
        }
        pos = index + 1;
    }
    None
}

/// Parse a part's `Content-Disposition` header value, returning its `name`
/// and optional `filename` parameters.
fn parse_content_disposition(header_block: &[u8]) -> Option<(String, Option<String>)> {
    let text = std::str::from_utf8(header_block).ok()?;
    let mut disposition = None;
    for line in text.split("\r\n") {
        let (name, value) = line.split_once(':')?;
        if name.trim().eq_ignore_ascii_case("content-disposition") {
            disposition = Some(value.trim());
        }
    }
    let value = disposition?;
    let mut parameters = value.split(';');
    if !parameters.next()?.trim().eq_ignore_ascii_case("form-data") {
        return None;
    }
    let mut name = None;
    let mut filename = None;
    for parameter in parameters {
        let (key, value) = parameter.split_once('=')?;
        let key = key.trim();
        let value = value.trim();
        let value = if let Some(quoted) = value.strip_prefix('"') {
            quoted.strip_suffix('"')?
        } else {
            value
        };
        if key.eq_ignore_ascii_case("name") {
            name = Some(value.to_owned());
        } else if key.eq_ignore_ascii_case("filename") {
            filename = Some(value.to_owned());
        }
    }
    Some((name?, filename))
}

/// Parse a `multipart/form-data` body and return the summary of the single
/// uploaded file part named `file`. Parts with `filename=""` are unselected
/// file inputs and are ignored; text fields with other names are ignored. Any
/// contract violation (malformed framing, a text field named `file`, repeated
/// or missing uploaded files) returns `None`.
pub fn parse_upload(body: &[u8], boundary: &str) -> Option<UploadSummary> {
    let mut delimiter = Vec::with_capacity(boundary.len() + 2);
    delimiter.extend_from_slice(b"--");
    delimiter.extend_from_slice(boundary.as_bytes());

    let mut pos = 0usize;
    let mut file: Option<Vec<u8>> = None;
    loop {
        if !body.get(pos..)?.starts_with(&delimiter) {
            return None;
        }
        pos += delimiter.len();
        if body.get(pos..)?.starts_with(b"--") {
            // Close delimiter; only an optional trailing CRLF may follow.
            pos += 2;
            if body.get(pos..)?.starts_with(b"\r\n") {
                pos += 2;
            }
            if pos != body.len() {
                return None;
            }
            break;
        }
        if !body.get(pos..)?.starts_with(b"\r\n") {
            return None;
        }
        pos += 2;

        let headers_end = find_subslice(body.get(pos..)?, b"\r\n\r\n")? + pos;
        let header_block = &body[pos..headers_end];
        pos = headers_end + 4;

        let content_end = find_next_delimiter(body, pos, &delimiter)?;
        let content = &body[pos..content_end];
        pos = content_end + 2;

        let (name, filename) = parse_content_disposition(header_block)?;
        if name == "file" {
            match filename {
                // A text field named `file` cannot supply the file.
                None => return None,
                // An unselected file input (`filename=""`) is ignored.
                Some(ref name) if name.is_empty() => {}
                Some(_) => {
                    if file.is_some() {
                        return None;
                    }
                    file = Some(content.to_vec());
                }
            }
        }
    }

    let bytes = file?;
    Some(UploadSummary {
        first_byte: bytes.first().copied(),
        last_byte: bytes.last().copied(),
        checksum: sha256_hex(&bytes),
    })
}

/// `{"first_byte":97,"last_byte":100,"checksum":"..."}`; byte samples are
/// `null` for an empty file.
pub fn upload_json(summary: &UploadSummary) -> String {
    let sample = |byte: Option<u8>| match byte {
        Some(byte) => byte.to_string(),
        None => "null".to_owned(),
    };
    format!(
        "{{\"first_byte\":{},\"last_byte\":{},\"checksum\":\"{}\"}}",
        sample(summary.first_byte),
        sample(summary.last_byte),
        summary.checksum
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn user_ids() {
        assert_eq!(user_id_from_path("00000042").as_deref(), Some("00000042"));
        assert_eq!(user_id_from_path("00000000").as_deref(), Some("00000000"));
        assert_eq!(
            user_id_from_path("%30%30%30%30%30%30%34%32").as_deref(),
            Some("00000042")
        );
        assert_eq!(
            user_id_from_path("000000%34%32").as_deref(),
            Some("00000042")
        );
        for invalid in [
            "0",
            "0000042",
            "000000042",
            "abcdefgh",
            "1234abcd",
            "12345.67",
            "-1234567",
            "+1234567",
            "1234567%20",
            "1234567%0A",
            "%0A12345678",
            "1234567%C3%A9",
            "1234567%",
            "1234567%2",
        ] {
            assert_eq!(user_id_from_path(invalid), None, "id {invalid:?}");
        }
    }

    #[test]
    fn seed_queries() {
        assert_eq!(
            parse_seed_query("seed=abcdefgh").as_deref(),
            Some("abcdefgh")
        );
        assert_eq!(
            parse_seed_query("%73eed=abcdefgh").as_deref(),
            Some("abcdefgh")
        );
        assert_eq!(
            parse_seed_query("seed=%61%62%63%64%65%66%67%68").as_deref(),
            Some("abcdefgh")
        );
        for invalid in [
            "",
            "seed",
            "seed=",
            "seed=abcdefg",
            "seed=abcdefghi",
            "seed=12345678",
            "seed=abcdefg1",
            "seed=ABCDEFGH",
            "seed=abcd-fgh",
            "seed=abcd+fgh",
            "seed=abcd%C3%A9fgh",
            "seed=abcdefgh%0A",
            "%0Aabcdefgh",
            "seed[]=abcdefgh",
            "seed[value]=abcdefgh",
            "seed%5B%5D=abcdefgh",
            "Seed=abcdefgh",
            "seed=abcdefgh&seed=zzzzzzzz",
            "seed=abcdefgh&seed=abcdefgh",
            "seed=abcdefgh&%73eed=zzzzzzzz",
            "%73eed=abcdefgh&seed=zzzzzzzz",
            "seed=abcdefgh&seed[]=zzzzzzzz",
            "seed=abcdefgh&count=100",
            "seed=abcdefgh&other=",
        ] {
            assert_eq!(parse_seed_query(invalid), None, "query {invalid:?}");
        }
    }

    #[test]
    fn serialization_bodies() {
        let body = serialization_json("abcdefgh");
        assert_eq!(body.matches("{\"seed\":\"abcdefgh\"}").count(), 100);
        assert!(body.starts_with('[') && body.ends_with(']'));
    }

    #[test]
    fn json_content_types() {
        for accepted in [
            "application/json",
            "application/json; charset=utf-8",
            "application/problem+json",
            "application/vnd.api+json",
            "application/vnd.benchmark+json; charset=utf-8",
            "text/x-json",
            "application/jsonrequest",
        ] {
            assert!(is_json_content_type(accepted), "type {accepted:?}");
        }
        for rejected in [
            "",
            "text/plain",
            "application/xml",
            "application/x-www-form-urlencoded",
            "application/jsonp",
        ] {
            assert!(!is_json_content_type(rejected), "type {rejected:?}");
        }
    }

    #[test]
    fn multipart_boundaries() {
        assert_eq!(
            multipart_boundary("multipart/form-data; boundary=benchmark-boundary"),
            Ok("benchmark-boundary".to_owned())
        );
        assert_eq!(
            multipart_boundary("multipart/form-data; boundary=x"),
            Ok("x".to_owned())
        );
        assert_eq!(
            multipart_boundary("multipart/form-data; boundary=\"quoted:boundary\""),
            Ok("quoted:boundary".to_owned())
        );
        assert_eq!(
            multipart_boundary("multipart/form-data"),
            Err(MediaTypeError::BadRequest)
        );
        for invalid in [
            "multipart/form-data; boundary=",
            "multipart/form-data; boundary=\"\"",
            "multipart/form-data; boundary=a@b",
            "multipart/form-data; boundary=\"a@b\"",
        ] {
            assert_eq!(
                multipart_boundary(invalid),
                Err(MediaTypeError::BadRequest),
                "type {invalid:?}"
            );
        }
        for unsupported in [
            "",
            "application/json",
            "text/plain",
            "application/x-www-form-urlencoded",
            "multipart/mixed",
        ] {
            assert_eq!(
                multipart_boundary(unsupported),
                Err(MediaTypeError::Unsupported),
                "type {unsupported:?}"
            );
        }
    }

    fn items_body(ids: &[serde_json::Value]) -> Vec<u8> {
        let items: Vec<serde_json::Value> = ids
            .iter()
            .map(|id| serde_json::json!({ "id": id }))
            .collect();
        serde_json::to_vec(&serde_json::json!({ "items": items })).unwrap()
    }

    #[test]
    fn deserialization_summaries() {
        let ids: Vec<serde_json::Value> = (0..100).map(|id| id.into()).collect();
        assert_eq!(deserialize_summary(&items_body(&ids)), Some((100, 4950)));

        let zeros = vec![serde_json::json!(0); 100];
        assert_eq!(deserialize_summary(&items_body(&zeros)), Some((100, 0)));

        let max = vec![serde_json::json!(1000000); 100];
        assert_eq!(
            deserialize_summary(&items_body(&max)),
            Some((100, 100_000_000))
        );

        let floats = vec![serde_json::json!(2.0); 100];
        assert_eq!(deserialize_summary(&items_body(&floats)), Some((100, 200)));

        let exponents = vec![serde_json::json!(2e0); 100];
        assert_eq!(
            deserialize_summary(&items_body(&exponents)),
            Some((100, 200))
        );

        // Extra fields are ignored.
        let extra = serde_json::to_vec(&serde_json::json!({
            "items": (0..100)
                .map(|id| serde_json::json!({"id": id, "name": "example"}))
                .collect::<Vec<_>>(),
            "id": 1000000,
            "metadata": { "items": [1, 2, 3] }
        }))
        .unwrap();
        assert_eq!(deserialize_summary(&extra), Some((100, 4950)));
    }

    #[test]
    fn deserialization_rejections() {
        let ids: Vec<serde_json::Value> = (0..100).map(|id| id.into()).collect();
        let valid = items_body(&ids);

        for invalid in [
            &b""[..],
            b" \r\n\t",
            b"{",
            b"{\"items\":[",
            b"{}",
            b"null",
            b"[]",
            b"true",
            b"42",
            b"\"text\"",
            b"{\"items\":[]} garbage",
            b"{}{}",
            b"{items:[]}",
            b"{\"items\":[],}",
        ] {
            assert_eq!(deserialize_summary(invalid), None);
        }

        // Wrong item counts.
        for count in [0usize, 1, 99, 101, 200] {
            let ids: Vec<serde_json::Value> = (0..count).map(|id| id.into()).collect();
            assert_eq!(
                deserialize_summary(&items_body(&ids)),
                None,
                "count {count}"
            );
        }

        // Non-array items, non-object items, invalid ids.
        assert_eq!(deserialize_summary(b"{\"items\": null}"), None);
        assert_eq!(deserialize_summary(b"{\"items\": 100}"), None);
        let mut bad = ids.clone();
        bad[50] = serde_json::json!(null);
        assert_eq!(deserialize_summary(&items_body(&bad)), None);
        for id in [
            serde_json::json!(false),
            serde_json::json!(true),
            serde_json::json!("2"),
            serde_json::json!(1.5),
            serde_json::json!(-1),
            serde_json::json!(1000001),
            serde_json::json!([]),
            serde_json::json!({}),
        ] {
            let mut bad = ids.clone();
            bad[50] = id;
            assert_eq!(deserialize_summary(&items_body(&bad)), None);
        }

        // The valid body still parses (sanity check for the rejection cases).
        assert_eq!(deserialize_summary(&valid), Some((100, 4950)));
    }

    fn multipart_body(parts: &[(&str, Option<&str>, &[u8])], boundary: &str) -> Vec<u8> {
        let mut body = Vec::new();
        for (name, filename, content) in parts {
            body.extend_from_slice(format!("--{boundary}\r\n").as_bytes());
            let mut disposition = format!("Content-Disposition: form-data; name=\"{name}\"");
            if let Some(filename) = filename {
                disposition.push_str(&format!("; filename=\"{filename}\""));
            }
            body.extend_from_slice(disposition.as_bytes());
            body.extend_from_slice(b"\r\n\r\n");
            body.extend_from_slice(content);
            body.extend_from_slice(b"\r\n");
        }
        body.extend_from_slice(format!("--{boundary}--\r\n").as_bytes());
        body
    }

    #[test]
    fn upload_summaries() {
        let fixture: Vec<u8> = (b'a'..=b'd').cycle().take(4096).collect();
        let body = multipart_body(
            &[("file", Some("payload.bin"), &fixture)],
            "benchmark-boundary",
        );
        let summary = parse_upload(&body, "benchmark-boundary").unwrap();
        assert_eq!(summary.first_byte, Some(b'a'));
        assert_eq!(summary.last_byte, Some(fixture[4095]));
        assert_eq!(summary.checksum, sha256_hex(&fixture));

        // Empty file with a nonempty filename is a valid upload.
        let body = multipart_body(&[("file", Some("empty.bin"), b"")], "b");
        let summary = parse_upload(&body, "b").unwrap();
        assert_eq!(summary.first_byte, None);
        assert_eq!(summary.last_byte, None);
        assert_eq!(summary.checksum, sha256_hex(b""));

        // Text fields around the file are ignored.
        let body = multipart_body(
            &[
                ("description", None, b"before"),
                ("file", Some("payload.bin"), b"data"),
                ("note", None, b"after"),
            ],
            "b",
        );
        assert!(parse_upload(&body, "b").is_some());

        // Boundary-like content inside the file is not a delimiter.
        let body = multipart_body(&[("file", Some("payload.bin"), b"prefix--b-suffix")], "b");
        let summary = parse_upload(&body, "b").unwrap();
        assert_eq!(summary.first_byte, Some(b'p'));
        assert_eq!(summary.last_byte, Some(b'x'));
    }

    #[test]
    fn upload_rejections() {
        let boundary = "benchmark-boundary";
        let file = multipart_body(&[("file", Some("payload.bin"), b"data")], boundary);

        // No file part at all.
        let body = multipart_body(&[], boundary);
        assert!(parse_upload(&body, boundary).is_none());
        // Wrong field name.
        let body = multipart_body(&[("other", Some("payload.bin"), b"data")], boundary);
        assert!(parse_upload(&body, boundary).is_none());
        // Text field named `file`.
        let body = multipart_body(&[("file", None, b"text")], boundary);
        assert!(parse_upload(&body, boundary).is_none());
        // Repeated uploaded files.
        let body = multipart_body(
            &[
                ("file", Some("a.bin"), b"one"),
                ("file", Some("b.bin"), b"two"),
            ],
            boundary,
        );
        assert!(parse_upload(&body, boundary).is_none());
        // Only unselected file inputs.
        let body = multipart_body(&[("file", Some(""), b"")], boundary);
        assert!(parse_upload(&body, boundary).is_none());
        // Repeated with an unselected input still counts the uploads.
        let body = multipart_body(
            &[
                ("file", Some("a.bin"), b"one"),
                ("file", Some(""), b""),
                ("file", Some("b.bin"), b"two"),
            ],
            boundary,
        );
        assert!(parse_upload(&body, boundary).is_none());
        // Malformed framing.
        assert!(parse_upload(b"", boundary).is_none());
        assert!(parse_upload(b"--benchmark-boundary\r\n", boundary).is_none());
        assert!(parse_upload(b"--wrong-boundary--\r\n", boundary).is_none());
        assert!(
            parse_upload(
                b"--benchmark-boundary\r\nContent-Disposition: form-data; name=\"file\"",
                boundary
            )
            .is_none()
        );
        // Unselected inputs before and after a valid file are fine.
        let body = multipart_body(
            &[
                ("file", Some(""), b""),
                ("file", Some("payload.bin"), b"data"),
                ("file", Some(""), b""),
            ],
            boundary,
        );
        assert!(parse_upload(&body, boundary).is_some());

        // The valid body still parses (sanity check for the rejection cases).
        assert!(parse_upload(&file, boundary).is_some());
    }
}
