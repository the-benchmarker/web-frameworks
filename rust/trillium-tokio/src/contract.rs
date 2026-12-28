//! Pure v2 contract logic shared by the route handlers (SCENARIO.md).

use serde::Serialize;

/// The decoded, validated eight-digit user ID of a `/user/{id}` path parameter,
/// or `None` when the parameter is not exactly eight ASCII digits after
/// percent-decoding.
pub fn user_id(raw: &str) -> Option<String> {
    let decoded: Vec<u8> = percent_encoding::percent_decode_str(raw).collect();
    if decoded.len() == 8 && decoded.iter().all(|byte| byte.is_ascii_digit()) {
        // ASCII digits are always valid UTF-8.
        Some(String::from_utf8(decoded).expect("ASCII digits are valid UTF-8"))
    } else {
        None
    }
}

/// The validated `seed` value of a `/serialization` query string: exactly one
/// parameter named `seed` (percent-decoded) holding eight lowercase ASCII
/// letters. Repeated or extra parameters, including percent-encoded names such
/// as `%73eed`, yield `None`.
pub fn serialization_seed(query: &str) -> Option<String> {
    let mut params = form_urlencoded::parse(query.as_bytes());
    let (name, seed) = params.next()?;
    if name != "seed" || params.next().is_some() {
        return None;
    }
    (seed.len() == 8 && seed.bytes().all(|byte| byte.is_ascii_lowercase()))
        .then(|| seed.into_owned())
}

/// The media type essence of a `Content-Type` header: the part before the first
/// `;`, trimmed.
pub fn media_type(content_type: &str) -> &str {
    content_type.split(';').next().unwrap_or("").trim()
}

/// Whether the `Content-Type` is a JSON media type accepted by
/// `/deserialization`: `application/json`, the legacy aliases `text/x-json`
/// and `application/jsonrequest`, or any type with a `+json` suffix.
pub fn is_json_media_type(content_type: &str) -> bool {
    let essence = media_type(content_type).to_ascii_lowercase();
    essence == "application/json"
        || essence == "text/x-json"
        || essence == "application/jsonrequest"
        || (essence.contains('/') && essence.ends_with("+json"))
}

/// The response of `/deserialization` for a valid request body.
#[derive(Serialize)]
pub struct Summary {
    pub count: usize,
    pub checksum: u64,
}

/// Parses and validates a `/deserialization` body: a JSON object with an
/// `items` array of exactly 100 objects, each carrying a numeric, integral `id`
/// between 0 and 1000000 inclusive. Returns the item count and the sum of the
/// IDs, or `None` when the body does not match the schema.
pub fn deserialize_summary(body: &[u8]) -> Option<Summary> {
    let root: serde_json::Value = serde_json::from_slice(body).ok()?;
    let items = root.as_object()?.get("items")?.as_array()?;
    if items.len() != 100 {
        return None;
    }
    let mut checksum = 0u64;
    for item in items {
        checksum += integral_id(item.as_object()?.get("id")?)?;
    }
    Some(Summary {
        count: items.len(),
        checksum,
    })
}

/// A numeric, integral JSON value between 0 and 1000000 inclusive. Both `2`
/// and `2.0` are valid; strings, booleans, null, and fractional values are not.
fn integral_id(value: &serde_json::Value) -> Option<u64> {
    let number = value.as_number()?;
    if let Some(unsigned) = number.as_u64() {
        (unsigned <= 1_000_000).then_some(unsigned)
    } else if let Some(signed) = number.as_i64() {
        (0..=1_000_000).contains(&signed).then_some(signed as u64)
    } else {
        let float = number.as_f64()?;
        (float.is_finite() && (0.0..=1_000_000.0).contains(&float) && float.fract() == 0.0)
            .then_some(float as u64)
    }
}

/// Whether `boundary` follows RFC 2046 section 5.1.1: one to seventy allowed
/// characters, not ending in a space. `@` is not allowed, quoted or not.
pub fn valid_boundary(boundary: &str) -> bool {
    let allowed = |byte: u8| byte.is_ascii_alphanumeric() || b"'()+_,-./:=? ".contains(&byte);
    (1..=70).contains(&boundary.len()) && boundary.bytes().all(allowed) && !boundary.ends_with(' ')
}

/// The response of `/upload` describing the uploaded file contents.
#[derive(Serialize)]
pub struct Upload {
    pub first_byte: Option<u8>,
    pub last_byte: Option<u8>,
    pub checksum: String,
}

/// Formats a UNIX timestamp as an IMF-fixdate (`Date` header value,
/// RFC 9110 section 5.6.7), using only the standard library.
pub fn http_date(secs: u64) -> String {
    const WEEKDAYS: [&str; 7] = ["Thu", "Fri", "Sat", "Sun", "Mon", "Tue", "Wed"];
    const MONTHS: [&str; 12] = [
        "Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec",
    ];
    let days = (secs / 86_400) as i64;
    let secs_of_day = secs % 86_400;
    let (hour, minute, second) = (
        secs_of_day / 3600,
        (secs_of_day % 3600) / 60,
        secs_of_day % 60,
    );
    // Civil calendar from day count (Howard Hinnant's algorithm).
    let z = days + 719_468;
    let era = if z >= 0 { z } else { z - 146_096 } / 146_097;
    let doe = (z - era * 146_097) as u64;
    let yoe = (doe - doe / 1460 + doe / 36_524 - doe / 146_096) / 365;
    let y = yoe as i64 + era * 400;
    let doy = doe - (365 * yoe + yoe / 4 - yoe / 100);
    let mp = (5 * doy + 2) / 153;
    let day = doy - (153 * mp + 2) / 5 + 1;
    let month = if mp < 10 { mp + 3 } else { mp - 9 };
    let year = if month <= 2 { y + 1 } else { y };
    let weekday = WEEKDAYS[days.rem_euclid(7) as usize];
    format!(
        "{weekday}, {day:02} {} {year:04} {hour:02}:{minute:02}:{second:02} GMT",
        MONTHS[(month - 1) as usize]
    )
}

/// The current time as an IMF-fixdate for a `Date` response header.
pub fn http_date_now() -> String {
    let secs = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map_or(0, |duration| duration.as_secs());
    http_date(secs)
}

#[cfg(test)]
mod tests {
    use super::http_date;

    #[test]
    fn rfc_example() {
        // RFC 9110 section 5.6.7 example: Sun, 06 Nov 1994 08:49:37 GMT.
        assert_eq!(http_date(784_111_777), "Sun, 06 Nov 1994 08:49:37 GMT");
        // The UNIX epoch: Thu, 01 Jan 1970 00:00:00 GMT.
        assert_eq!(http_date(0), "Thu, 01 Jan 1970 00:00:00 GMT");
    }
}
