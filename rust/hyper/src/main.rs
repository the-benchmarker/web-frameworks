mod contract;
use std::convert::Infallible;
use http_body_util::{BodyExt, Full};
use hyper::{body::{Bytes, Incoming}, header::CONTENT_TYPE, server::conn::http1,
    service::service_fn, Method, Request, Response, StatusCode};
use hyper_util::rt::TokioIo;
use tokio::net::TcpListener;
use serde_json::Value;

type Reply = Response<Full<Bytes>>;
fn reply(status: StatusCode, value: Option<Value>) -> Reply {
    let mut response = Response::new(Full::new(Bytes::new()));
    *response.status_mut() = status;
    if let Some(value) = value {
        response.headers_mut().insert(CONTENT_TYPE, "application/json".parse().unwrap());
        *response.body_mut() = Full::new(Bytes::from(value.to_string()));
    }
    response
}
fn result(value: Option<Value>) -> Reply {
    if value.is_some() { reply(StatusCode::OK, value) } else { reply(StatusCode::BAD_REQUEST, None) }
}
async fn handle(req: Request<Incoming>) -> Result<Reply, Infallible> {
    let method = req.method().clone();
    let path = req.uri().path().to_owned();
    let query = req.uri().query().unwrap_or("").to_owned();
    let ct = req.headers().get(CONTENT_TYPE).and_then(|v| v.to_str().ok()).unwrap_or("").to_owned();
    let bad = || reply(StatusCode::BAD_REQUEST, None);
    let response = match (&method, path.as_str()) {
        (&Method::GET, "/") | (&Method::POST, "/user") => reply(StatusCode::OK, None),
        (&Method::GET, "/serialization") => result(contract::serialize(&query)),
        (&Method::GET, p) if p.starts_with("/user/") && !p[6..].contains('/') => {
            match percent_encoding::percent_decode_str(&p[6..]).decode_utf8() {
                Ok(id) => result(contract::user(&id)),
                Err(_) => bad(),
            }
        }
        (&Method::POST, "/deserialization") => {
            if !contract::is_json(&ct) { reply(StatusCode::UNSUPPORTED_MEDIA_TYPE, None) }
            else if !query.is_empty() { bad() }
            else {
                match req.into_body().collect().await {
                    Ok(body) => result(contract::deserialize(&body.to_bytes())),
                    Err(_) => bad(),
                }
            }
        }
        (&Method::POST, "/upload") => {
            if contract::media(&ct) != "multipart/form-data" { reply(StatusCode::UNSUPPORTED_MEDIA_TYPE, None) }
            else if !contract::valid_multipart(&ct) { bad() }
            else {
                match req.into_body().collect().await {
                    Err(_) => bad(),
                    Ok(body) => {
                        let boundary = multer::parse_boundary(&ct).unwrap();
                        let bytes = body.to_bytes();
                        let stream = futures_util::stream::once(async move { Ok::<_, Infallible>(bytes) });
                        let mut multipart = multer::Multipart::new(stream, boundary);
                        let mut file = None;
                        loop {
                            let mut field = match multipart.next_field().await {
                                Ok(Some(field)) => field,
                                Ok(None) => break,
                                Err(_) => return Ok(bad()),
                            };
                            if field.name() != Some("file") { continue; }
                            match field.file_name() {
                                Some("") => continue,
                                None => return Ok(bad()),
                                Some(_) => (),
                            }
                            if file.is_some() { return Ok(bad()); }
                            let mut hash = contract::FileHash::new();
                            loop {
                                match field.chunk().await {
                                    Ok(Some(chunk)) => hash.update(&chunk),
                                    Ok(None) => break,
                                    Err(_) => return Ok(bad()),
                                }
                            }
                            file = Some(hash.finish());
                        }
                        result(file)
                    }
                }
            }
        }
        _ => reply(StatusCode::NOT_FOUND, None),
    };
    Ok(response)
}
#[tokio::main]
async fn main() -> std::io::Result<()> {
    let listener = TcpListener::bind("0.0.0.0:3000").await?;
    loop {
        let (stream, _) = listener.accept().await?;
        tokio::spawn(async move {
            let _ = http1::Builder::new().serve_connection(TokioIo::new(stream), service_fn(handle)).await;
        });
    }
}
