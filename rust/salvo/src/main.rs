mod contract;

use salvo::prelude::*;
use salvo::routing::*;

#[handler]
async fn index(_req: &mut Request, res: &mut Response) {
    res.status_code(StatusCode::OK);
}

#[handler]
async fn get_user(req: &mut Request, res: &mut Response) {
    let id = req
        .params()
        .get("id")
        .map(|s| s.to_string())
        .unwrap_or_default();
    match contract::user(&id) {
        Some(v) => res.render(Json(v)),
        None => {
            res.status_code(StatusCode::BAD_REQUEST);
        }
    }
}

#[handler]
async fn post_user(_req: &mut Request, res: &mut Response) {
    res.status_code(StatusCode::OK);
}

#[handler]
async fn serialization(req: &mut Request, res: &mut Response) {
    let query = req.uri().query().map(|q| q.to_string()).unwrap_or_default();
    match contract::serialize(&query) {
        Some(v) => res.render(Json(v)),
        None => {
            res.status_code(StatusCode::BAD_REQUEST);
        }
    }
}

#[handler]
async fn deserialization(req: &mut Request, res: &mut Response) {
    let ct = req
        .headers()
        .get("content-type")
        .and_then(|v| v.to_str().ok())
        .unwrap_or("")
        .to_string();
    if !contract::is_json(&ct) {
        res.status_code(StatusCode::UNSUPPORTED_MEDIA_TYPE);
        return;
    }
    if req.uri().query().is_some_and(|q| !q.is_empty()) {
        res.status_code(StatusCode::BAD_REQUEST);
        return;
    }
    let body = match req.payload_with_max_size(16 * 1024 * 1024).await {
        Ok(body) => body,
        Err(_) => {
            res.status_code(StatusCode::BAD_REQUEST);
            return;
        }
    };
    match contract::deserialize(&body) {
        Some(v) => res.render(Json(v)),
        None => {
            res.status_code(StatusCode::BAD_REQUEST);
        }
    }
}

#[handler]
async fn upload(req: &mut Request, res: &mut Response) {
    let ct = req
        .headers()
        .get("content-type")
        .and_then(|v| v.to_str().ok())
        .unwrap_or("")
        .to_string();
    if contract::media(&ct) != "multipart/form-data" {
        res.status_code(StatusCode::UNSUPPORTED_MEDIA_TYPE);
        return;
    }
    if !contract::valid_multipart(&ct) {
        res.status_code(StatusCode::BAD_REQUEST);
        return;
    }
    let Ok(m) = ct.parse::<mime::Mime>() else {
        res.status_code(StatusCode::BAD_REQUEST);
        return;
    };
    let Some(boundary) = m.get_param("boundary") else {
        res.status_code(StatusCode::BAD_REQUEST);
        return;
    };
    let boundary = boundary.as_str().to_string();

    let body = match req.payload_with_max_size(16 * 1024 * 1024).await {
        Ok(body) => body,
        Err(_) => {
            res.status_code(StatusCode::BAD_REQUEST);
            return;
        }
    };
    let Some(file_content) = contract::parse_multipart(body.to_vec(), &boundary).await else {
        res.status_code(StatusCode::BAD_REQUEST);
        return;
    };

    let mut hash = contract::FileHash::new();
    hash.update(&file_content);
    res.render(Json(hash.finish()));
}

#[tokio::main]
async fn main() {
    let router = Router::new()
        .get(index)
        .push(
            Router::with_path("user")
                .post(post_user)
                .push(Router::with_path("{id}").filter(get()).goal(get_user)),
        )
        .push(Router::with_path("serialization").get(serialization))
        .push(Router::with_path("deserialization").post(deserialization))
        .push(Router::with_path("upload").post(upload));

    let acceptor = TcpListener::new("0.0.0.0:3000").bind().await;
    Server::new(acceptor).serve(router).await
}
