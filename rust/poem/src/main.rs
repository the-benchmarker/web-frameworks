mod contract;
use poem::{handler, get, post, Body, IntoResponse, Request, Response, Route, Server};
use poem::http::StatusCode;
use poem::listener::TcpListener;
use poem::web::{Json, Multipart, Path};
use serde_json::Value;

fn reply(status: u16, value: Option<Value>) -> Response {
    let code = StatusCode::from_u16(status).unwrap();
    match value {
        Some(value) => (code, Json(value)).into_response(),
        None => code.into_response(),
    }
}
fn content_type(req: &Request) -> &str {
    req.headers().get("content-type").and_then(|v| v.to_str().ok()).unwrap_or("")
}
#[handler] async fn empty() -> Response { reply(200, None) }
#[handler] async fn user(Path(id): Path<String>) -> Response {
    let value = contract::user(&id);
    reply(if value.is_some() { 200 } else { 400 }, value)
}
#[handler] async fn serialize(req: &Request) -> Response {
    let value = contract::serialize(req.uri().query().unwrap_or(""));
    reply(if value.is_some() { 200 } else { 400 }, value)
}
#[handler] async fn deserialize(req: &Request, body: Body) -> Response {
    if !contract::is_json(content_type(req)) { return reply(415, None); }
    if req.uri().query().is_some_and(|q| !q.is_empty()) { return reply(400, None); }
    let Ok(bytes) = body.into_bytes().await else { return reply(400, None) };
    let value = contract::deserialize(&bytes);
    reply(if value.is_some() { 200 } else { 400 }, value)
}
#[handler] async fn upload(req: &Request, multipart: Result<Multipart, poem::Error>) -> Response {
    let ct = content_type(req);
    if contract::media(ct) != "multipart/form-data" { return reply(415, None); }
    if !contract::valid_multipart(ct) { return reply(400, None); }
    let Ok(mut multipart) = multipart else { return reply(400, None) };
    let mut value = None;
    loop {
        let mut field = match multipart.next_field().await {
            Ok(Some(field)) => field,
            Ok(None) => break,
            Err(_) => return reply(400, None),
        };
        if field.name() != Some("file") { continue; }
        match field.file_name() {
            Some("") => continue,
            None => return reply(400, None),
            Some(_) => (),
        }
        if value.is_some() { return reply(400, None); }
        let mut hash = contract::FileHash::new();
        loop {
            match field.chunk().await {
                Ok(Some(chunk)) => hash.update(&chunk),
                Ok(None) => break,
                Err(_) => return reply(400, None),
            }
        }
        value = Some(hash.finish());
    }
    reply(if value.is_some() { 200 } else { 400 }, value)
}
#[tokio::main]
async fn main() -> std::io::Result<()> {
    let app = Route::new().at("/", get(empty)).at("/user/:id", get(user))
        .at("/user", post(empty)).at("/serialization", get(serialize))
        .at("/deserialization", post(deserialize)).at("/upload", post(upload));
    Server::new(TcpListener::bind("0.0.0.0:3000")).run(app).await
}
