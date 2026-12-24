mod contract;
use actix_multipart::{Multipart, MultipartError};
use actix_web::{web, App, HttpRequest, HttpResponse, HttpServer};
use futures_util::StreamExt;
use serde_json::Value;

fn reply(value: Option<Value>) -> HttpResponse {
    match value {
        Some(value) => HttpResponse::Ok().json(value),
        None => HttpResponse::BadRequest().finish(),
    }
}
fn content_type(req: &HttpRequest) -> &str {
    req.headers().get("content-type").and_then(|v| v.to_str().ok()).unwrap_or("")
}
async fn empty() -> HttpResponse { HttpResponse::Ok().finish() }
async fn user(id: web::Path<String>) -> HttpResponse { reply(contract::user(&id)) }
async fn serialize(req: HttpRequest) -> HttpResponse { reply(contract::serialize(req.query_string())) }
async fn deserialize(req: HttpRequest, body: web::Bytes) -> HttpResponse {
    if !contract::is_json(content_type(&req)) { return HttpResponse::UnsupportedMediaType().finish(); }
    if !req.query_string().is_empty() { return HttpResponse::BadRequest().finish(); }
    reply(contract::deserialize(&body))
}
async fn upload(req: HttpRequest, multipart: Result<Multipart, MultipartError>) -> HttpResponse {
    let ct = content_type(&req);
    if contract::media(ct) != "multipart/form-data" { return HttpResponse::UnsupportedMediaType().finish(); }
    if !contract::valid_multipart(ct) { return HttpResponse::BadRequest().finish(); }
    let Ok(mut multipart) = multipart else { return HttpResponse::BadRequest().finish() };
    let mut file = None;
    while let Some(field) = multipart.next().await {
        let mut field = match field { Ok(f) => f, Err(_) => return HttpResponse::BadRequest().finish() };
        if field.name() != Some("file") { continue; }
        let disposition = field.content_disposition();
        match disposition.get_filename() {
            Some("") => continue,
            None => return HttpResponse::BadRequest().finish(),
            Some(_) => (),
        }
        if file.is_some() { return HttpResponse::BadRequest().finish(); }
        let mut hash = contract::FileHash::new();
        while let Some(chunk) = field.next().await {
            match chunk { Ok(chunk) => hash.update(&chunk), Err(_) => return HttpResponse::BadRequest().finish() }
        }
        file = Some(hash.finish());
    }
    reply(file)
}
#[actix_web::main]
async fn main() -> std::io::Result<()> {
    HttpServer::new(|| App::new()
        .route("/", web::get().to(empty))
        .route("/user/{id}", web::get().to(user))
        .route("/user", web::post().to(empty))
        .route("/serialization", web::get().to(serialize))
        .route("/deserialization", web::post().to(deserialize))
        .route("/upload", web::post().to(upload)))
        .bind(("0.0.0.0", 3000))?.run().await
}
