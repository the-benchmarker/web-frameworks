mod contract;

use tide::{Request, Response, StatusCode};

fn json_response(value: serde_json::Value) -> Response {
    let body = serde_json::to_string(&value).unwrap_or_default();
    let mut res = Response::new(StatusCode::Ok);
    res.set_body(body);
    res.insert_header("Content-Type", "application/json");
    res
}

fn error_response(status: StatusCode) -> Response {
    Response::new(status)
}

async fn handle_index(_req: Request<()>) -> tide::Result<Response> {
    Ok(Response::new(StatusCode::Ok))
}

async fn handle_user(req: Request<()>) -> tide::Result<Response> {
    let id = req.param("id").unwrap_or("").to_string();
    match contract::user(&id) {
        Some(v) => Ok(json_response(v)),
        None => Ok(error_response(StatusCode::BadRequest)),
    }
}

async fn handle_user_post(_req: Request<()>) -> tide::Result<Response> {
    Ok(Response::new(StatusCode::Ok))
}

async fn handle_serialization(req: Request<()>) -> tide::Result<Response> {
    let query = req.url().query().unwrap_or("").to_string();
    match contract::serialize(&query) {
        Some(v) => Ok(json_response(v)),
        None => Ok(error_response(StatusCode::BadRequest)),
    }
}

async fn handle_deserialization(mut req: Request<()>) -> tide::Result<Response> {
    let ct = req
        .header("content-type")
        .map(|h| h.as_str().to_string())
        .unwrap_or_default();
    if !contract::is_json(&ct) {
        return Ok(error_response(StatusCode::UnsupportedMediaType));
    }
    if req.url().query().is_some_and(|q| !q.is_empty()) {
        return Ok(error_response(StatusCode::BadRequest));
    }
    let body = req.body_bytes().await?;
    match contract::deserialize(&body) {
        Some(v) => Ok(json_response(v)),
        None => Ok(error_response(StatusCode::BadRequest)),
    }
}

async fn handle_upload(mut req: Request<()>) -> tide::Result<Response> {
    let ct = req
        .header("content-type")
        .map(|h| h.as_str().to_string())
        .unwrap_or_default();
    if contract::media(&ct) != "multipart/form-data" {
        return Ok(error_response(StatusCode::UnsupportedMediaType));
    }
    if !contract::valid_multipart(&ct) {
        return Ok(error_response(StatusCode::BadRequest));
    }
    let Ok(m) = ct.parse::<mime::Mime>() else {
        return Ok(error_response(StatusCode::BadRequest));
    };
    let Some(boundary) = m.get_param("boundary") else {
        return Ok(error_response(StatusCode::BadRequest));
    };
    let boundary = boundary.as_str().to_string();

    let body = req.body_bytes().await?;
    let Some(file_content) = contract::parse_multipart(body, &boundary).await else {
        return Ok(error_response(StatusCode::BadRequest));
    };

    let mut hash = contract::FileHash::new();
    hash.update(&file_content);
    Ok(json_response(hash.finish()))
}

#[async_std::main]
async fn main() -> tide::Result<()> {
    let mut app = tide::new();

    app.at("/").get(handle_index);
    app.at("/user/:id").get(handle_user);
    app.at("/user").post(handle_user_post);
    app.at("/serialization").get(handle_serialization);
    app.at("/deserialization").post(handle_deserialization);
    app.at("/upload").post(handle_upload);

    app.listen("0.0.0.0:3000").await?;
    Ok(())
}
