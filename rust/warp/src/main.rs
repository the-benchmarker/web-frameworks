mod contract;
use warp::{Filter, Reply};
use warp::http::StatusCode;
use warp::reply::Response;
use serde_json::Value;
use futures_util::StreamExt;
use bytes::Buf;
use std::convert::Infallible;

fn reply(status: u16, value: Option<Value>) -> Response {
    let status = StatusCode::from_u16(status).unwrap();
    match value {
        Some(value) => warp::reply::with_status(warp::reply::json(&value), status).into_response(),
        None => warp::reply::with_status("", status).into_response(),
    }
}
fn result(value: Option<Value>) -> Response { reply(if value.is_some() { 200 } else { 400 }, value) }
async fn upload(ct: Option<String>, form: Option<warp::multipart::FormData>) -> Result<Response, Infallible> {
    let ct = ct.as_deref().unwrap_or("");
    if contract::media(ct) != "multipart/form-data" { return Ok(reply(415, None)); }
    if !contract::valid_multipart(ct) { return Ok(reply(400, None)); }
    let Some(mut form) = form else { return Ok(reply(400, None)) };
    let mut value = None;
    while let Some(part) = form.next().await {
        let part = match part { Ok(p) => p, Err(_) => return Ok(reply(400, None)) };
        if part.name() != "file" { continue; }
        match part.filename() {
            Some("") => continue,
            None => return Ok(reply(400, None)),
            Some(_) => (),
        }
        if value.is_some() { return Ok(reply(400, None)); }
        let mut hash = contract::FileHash::new();
        let mut stream = part.stream();
        while let Some(chunk) = stream.next().await {
            let mut chunk = match chunk { Ok(c) => c, Err(_) => return Ok(reply(400, None)) };
            let n = chunk.remaining();
            hash.update(&chunk.copy_to_bytes(n));
        }
        value = Some(hash.finish());
    }
    Ok(result(value))
}
#[tokio::main]
async fn main() {
    let index = warp::path::end().and(warp::get()).map(|| reply(200, None));
    let user = warp::path!("user" / String).and(warp::get()).map(|id: String| result(contract::user(&id)));
    let create = warp::path("user").and(warp::path::end()).and(warp::post()).map(|| reply(200, None));
    let serialize = warp::path("serialization").and(warp::path::end()).and(warp::get())
        .and(warp::query::raw()).map(|q: String| result(contract::serialize(&q)));
    let deserialize = warp::path("deserialization").and(warp::path::end()).and(warp::post())
        .and(warp::header::optional::<String>("content-type")).and(warp::query::raw())
        .and(warp::body::bytes()).map(|ct: Option<String>, q: String, data: bytes::Bytes| {
            if !contract::is_json(ct.as_deref().unwrap_or("")) { return reply(415, None); }
            if !q.is_empty() { return reply(400, None); }
            result(contract::deserialize(&data))
        });
    let upload_route = warp::path("upload").and(warp::path::end()).and(warp::post())
        .and(warp::header::optional::<String>("content-type"))
        .and(warp::multipart::form().max_length(32 * 1024 * 1024).map(Some)
            .or(warp::any().map(|| None)).unify())
        .and_then(upload);
    warp::serve(index.or(user).or(create).or(serialize).or(deserialize).or(upload_route))
        .run(([0, 0, 0, 0], 3000)).await;
}
