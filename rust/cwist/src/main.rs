//! the-benchmarker/web-frameworks v2 contract app on the CWIST Rust bindings.
//! See SCENARIO.md (v2 six-route scenario) for the contract.

use cwist::{App, JsonBuilder, Request, Response};
use sha2::{Digest, Sha256};

const ID_LEN: usize = 8;
const SEED_LEN: usize = 8;
const SERIALIZATION_ITEMS: usize = 100;
const DESERIALIZATION_ITEMS: usize = 100;
const MAX_ITEM_ID: f64 = 1_000_000.0;

fn send_json(res: &mut Response<'_>, jb: &JsonBuilder) {
    match jb.as_str() {
        Some(json) => {
            if res.add_header("Content-Type", "application/json").is_err()
                || res.set_body(json).is_err()
            {
                res.set_status(500);
            }
        }
        None => res.set_status(500),
    }
}

/// The media type before any ';', trimmed and lowercased.
fn media_type(req: &Request<'_>) -> Option<String> {
    let ct = req.header("Content-Type")?;
    let t = ct.split(';').next()?.trim_matches([' ', '\t']);
    if t.is_empty() { None } else { Some(t.to_ascii_lowercase()) }
}

fn is_json_media_type(t: &str) -> bool {
    if t == "application/json" || t == "text/x-json" || t == "application/jsonrequest" {
        return true;
    }
    // Structured syntax suffix: type/subtype+json (RFC 6839).
    match t.split_once('/') {
        Some((ty, sub)) => !ty.is_empty() && sub.len() > 5 && sub.ends_with("+json"),
        None => false,
    }
}

fn has_query(req: &Request<'_>) -> bool {
    req.query_string().is_some_and(|q| !q.is_empty())
}

fn user_id(req: &Request<'_>, res: &mut Response<'_>) {
    let id = match req.param("id") {
        Some(id) if id.len() == ID_LEN && id.bytes().all(|b| b.is_ascii_digit()) => id,
        _ => return res.set_status(400),
    };
    let Ok(mut jb) = JsonBuilder::new() else { return res.set_status(500) };
    jb.begin_object();
    if jb.add_string(Some("id"), id).is_err() {
        return res.set_status(500);
    }
    jb.end_object();
    send_json(res, &jb);
}

fn serialization(req: &Request<'_>, res: &mut Response<'_>) {
    // Count the raw '&'-separated parameters before the query map collapses
    // repeated names.
    let count = req.query_string().filter(|q| !q.is_empty()).map_or(0, |q| q.split('&').count());
    if count != 1 {
        return res.set_status(400);
    }
    let seed = match req.query("seed") {
        Some(s) if s.len() == SEED_LEN && s.bytes().all(|b| b.is_ascii_lowercase()) => s,
        _ => return res.set_status(400),
    };
    let Ok(mut jb) = JsonBuilder::new() else { return res.set_status(500) };
    if jb.begin_array(None).is_err() {
        return res.set_status(500);
    }
    for _ in 0..SERIALIZATION_ITEMS {
        jb.begin_object();
        if jb.add_string(Some("seed"), seed).is_err() {
            return res.set_status(500);
        }
        jb.end_object();
    }
    jb.end_array();
    send_json(res, &jb);
}

/// Sum the item IDs, or `None` if the document does not match the schema.
fn checksum_items(root: &serde_json::Value) -> Option<i64> {
    let items = root.as_object()?.get("items")?.as_array()?;
    if items.len() != DESERIALIZATION_ITEMS {
        return None;
    }
    let mut sum = 0i64;
    for item in items {
        let id = item.as_object()?.get("id")?;
        if !id.is_number() {
            return None;
        }
        let v = id.as_f64()?;
        if !(0.0..=MAX_ITEM_ID).contains(&v) || v.fract() != 0.0 {
            return None;
        }
        sum += v as i64;
    }
    Some(sum)
}

fn deserialization(req: &Request<'_>, res: &mut Response<'_>) {
    if !media_type(req).is_some_and(|t| is_json_media_type(&t)) {
        return res.set_status(415);
    }
    if has_query(req) || req.body().is_empty() {
        return res.set_status(400);
    }
    let sum = serde_json::from_slice::<serde_json::Value>(req.body())
        .ok()
        .and_then(|root| checksum_items(&root));
    let Some(sum) = sum.and_then(|s| i32::try_from(s).ok()) else {
        return res.set_status(400);
    };
    let Ok(mut jb) = JsonBuilder::new() else { return res.set_status(500) };
    jb.begin_object();
    if jb.add_int(Some("count"), DESERIALIZATION_ITEMS as i32).is_err()
        || jb.add_int(Some("checksum"), sum).is_err()
    {
        return res.set_status(500);
    }
    jb.end_object();
    send_json(res, &jb);
}

fn upload(req: &Request<'_>, res: &mut Response<'_>) {
    if media_type(req).as_deref() != Some("multipart/form-data") {
        return res.set_status(415);
    }
    let Some(form) = req.multipart() else { return res.set_status(400) };

    // Exactly one uploaded file named "file". A part with filename="" is an
    // unselected file input; a "file" part without a filename is a text field.
    let mut file = None;
    let mut files = 0;
    let mut text_file_field = false;
    for f in form.fields() {
        if f.name() != Some("file") {
            continue;
        }
        match f.filename() {
            None => text_file_field = true,
            Some(name) if !name.is_empty() => {
                file = Some(f);
                files += 1;
            }
            Some(_) => {}
        }
    }
    let Some(file) = file.filter(|_| !text_file_field && files == 1) else {
        return res.set_status(400);
    };

    let data = file.data();
    let hex: String = Sha256::digest(data).iter().map(|b| format!("{b:02x}")).collect();
    let Ok(mut jb) = JsonBuilder::new() else { return res.set_status(500) };
    jb.begin_object();
    let ok = match (data.first(), data.last()) {
        (Some(&first), Some(&last)) => {
            jb.add_int(Some("first_byte"), first.into()).is_ok()
                && jb.add_int(Some("last_byte"), last.into()).is_ok()
        }
        _ => jb.add_null(Some("first_byte")).is_ok() && jb.add_null(Some("last_byte")).is_ok(),
    };
    if !ok || jb.add_string(Some("checksum"), &hex).is_err() {
        return res.set_status(500);
    }
    jb.end_object();
    send_json(res, &jb);
}

fn main() -> Result<(), cwist::Error> {
    let mut app = App::new()?;
    app.get("/", |_req, _res| {})?;
    app.get("/user/:id", user_id)?;
    app.post("/user", |_req, _res| {})?;
    app.get("/serialization", serialization)?;
    app.post("/deserialization", deserialization)?;
    app.post("/upload", upload)?;
    // SAFETY: called from main while single-threaded, matching C's cwist_app_listen
    // (one forked worker per online CPU core), and main exits immediately after return.
    unsafe { app.listen_forking(3000) }
}
