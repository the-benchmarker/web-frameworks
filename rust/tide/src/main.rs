mod contract;
use serde_json::Value;
use tide::{Request, Response, StatusCode};

fn reply(status: u16, value: Option<Value>) -> Response {
    let mut response = Response::new(StatusCode::try_from(status).unwrap());
    if let Some(value) = value {
        response.insert_header("Content-Type", "application/json");
        response.set_body(value.to_string());
    }
    response
}
fn result(value: Option<Value>) -> Response { reply(if value.is_some() { 200 } else { 400 }, value) }
fn content_type(req: &Request<()>) -> String {
    req.header("Content-Type").map(|h| h.last().as_str().to_string()).unwrap_or_default()
}
async fn user(req: Request<()>) -> tide::Result {
    Ok(result(contract::user(req.param("id").unwrap_or(""))))
}
async fn serialize(req: Request<()>) -> tide::Result {
    Ok(result(contract::serialize(req.url().query().unwrap_or(""))))
}
async fn deserialize(mut req: Request<()>) -> tide::Result {
    if !contract::is_json(&content_type(&req)) { return Ok(reply(415, None)); }
    if req.url().query().is_some_and(|q| !q.is_empty()) { return Ok(reply(400, None)); }
    let bytes = match req.body_bytes().await { Ok(b) => b, Err(_) => return Ok(reply(400, None)) };
    Ok(result(contract::deserialize(&bytes)))
}
async fn upload(mut req: Request<()>) -> tide::Result {
    let ct = content_type(&req);
    if contract::media(&ct) != "multipart/form-data" { return Ok(reply(415, None)); }
    let bytes = match req.body_bytes().await { Ok(b) => b, Err(_) => return Ok(reply(400, None)) };
    let (status, value) = contract::upload(&ct, bytes).await;
    Ok(reply(status, value))
}
#[async_std::main]
async fn main() {
    let mut app = tide::new();
    app.at("/").get(|_: Request<()>| async { Ok(reply(200, None)) });
    app.at("/user/:id").get(user);
    app.at("/user").post(|_: Request<()>| async { Ok(reply(200, None)) });
    app.at("/serialization").get(serialize);
    app.at("/deserialization").post(deserialize);
    app.at("/upload").post(upload);
    app.listen("0.0.0.0:3000").await.unwrap();
}
