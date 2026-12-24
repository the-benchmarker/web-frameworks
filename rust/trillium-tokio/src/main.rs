mod contract;
use trillium::{Conn, Status};
use trillium_router::{Router, RouterConnExt};
use trillium_tokio::config;
use serde_json::Value;

fn reply(conn: Conn, status: u16, value: Option<Value>) -> Conn {
    let conn = conn.with_status(status);
    if let Some(value) = value {
        conn.with_response_header("Content-Type", "application/json").with_body(value.to_string())
    } else { conn }
}
fn result(conn: Conn, value: Option<Value>) -> Conn {
    reply(conn, if value.is_some() { 200 } else { 400 }, value)
}
async fn user(conn: Conn) -> Conn {
    let value = contract::user(conn.param("id").unwrap_or(""));
    result(conn, value)
}
async fn serialize(conn: Conn) -> Conn {
    let value = contract::serialize(conn.querystring());
    result(conn, value)
}
async fn deserialize(mut conn: Conn) -> Conn {
    let ct = conn.request_headers().get_str("content-type").unwrap_or("").to_string();
    if !contract::is_json(&ct) { return reply(conn, 415, None); }
    if !conn.querystring().is_empty() { return reply(conn, 400, None); }
    let bytes = match conn.request_body().read_bytes().await {
        Ok(b) => b, Err(_) => return reply(conn, 400, None),
    };
    result(conn, contract::deserialize(&bytes))
}
async fn upload(mut conn: Conn) -> Conn {
    let ct = conn.request_headers().get_str("content-type").unwrap_or("").to_string();
    if contract::media(&ct) != "multipart/form-data" { return reply(conn, 415, None); }
    let bytes = match conn.request_body().read_bytes().await {
        Ok(b) => b, Err(_) => return reply(conn, 400, None),
    };
    let (status, value) = contract::upload(&ct, bytes).await;
    reply(conn, status, value)
}
fn main() {
    config().with_host("0.0.0.0").with_port(3000).run(
        Router::new()
            .get("/", Status::Ok)
            .get("/user/:id", user)
            .post("/user", Status::Ok)
            .get("/serialization", serialize)
            .post("/deserialization", deserialize)
            .post("/upload", upload),
    );
}
