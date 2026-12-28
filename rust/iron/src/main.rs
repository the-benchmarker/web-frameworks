mod contract;

use std::io::Read;

use iron::{headers, prelude::*, status};
use router::Router;

fn json_response(body: String) -> Response {
    let mut response = Response::with((status::Ok, body));
    response.headers.set(headers::ContentType::json());
    response
}

fn content_type(request: &Request) -> String {
    request
        .headers
        .get_raw("Content-Type")
        .and_then(|values| values.first())
        .map(|value| String::from_utf8_lossy(value).into_owned())
        .unwrap_or_default()
}

fn read_body(request: &mut Request) -> Vec<u8> {
    let mut body = Vec::new();
    // hyper 0.10 de-chunks request bodies transparently.
    let _ = request.body.read_to_end(&mut body);
    body
}

fn index_handler(_: &mut Request) -> IronResult<Response> {
    Ok(Response::with(status::Ok))
}

fn user_handler(request: &mut Request) -> IronResult<Response> {
    let id = request
        .extensions
        .get::<Router>()
        .and_then(|router| router.find("id"))
        .unwrap_or("");
    match contract::user_id_from_path(id) {
        Some(id) => Ok(json_response(contract::user_json(&id))),
        None => Ok(Response::with(status::BadRequest)),
    }
}

fn user_register_handler(_: &mut Request) -> IronResult<Response> {
    Ok(Response::with(status::Ok))
}

fn serialization_handler(request: &mut Request) -> IronResult<Response> {
    let query = request.url.query().unwrap_or("");
    match contract::parse_seed_query(query) {
        Some(seed) => Ok(json_response(contract::serialization_json(&seed))),
        None => Ok(Response::with(status::BadRequest)),
    }
}

fn deserialization_handler(request: &mut Request) -> IronResult<Response> {
    let body = read_body(request);
    if !contract::is_json_content_type(&content_type(request)) {
        return Ok(Response::with(status::UnsupportedMediaType));
    }
    if request.url.query().is_some_and(|query| !query.is_empty()) {
        return Ok(Response::with(status::BadRequest));
    }
    match contract::deserialize_summary(&body) {
        Some((count, checksum)) => Ok(json_response(contract::summary_json(count, checksum))),
        None => Ok(Response::with(status::BadRequest)),
    }
}

fn upload_handler(request: &mut Request) -> IronResult<Response> {
    let body = read_body(request);
    let boundary = match contract::multipart_boundary(&content_type(request)) {
        Ok(boundary) => boundary,
        Err(contract::MediaTypeError::Unsupported) => {
            return Ok(Response::with(status::UnsupportedMediaType));
        }
        Err(contract::MediaTypeError::BadRequest) => {
            return Ok(Response::with(status::BadRequest));
        }
    };
    match contract::parse_upload(&body, &boundary) {
        Some(summary) => Ok(json_response(contract::upload_json(&summary))),
        None => Ok(Response::with(status::BadRequest)),
    }
}

fn main() {
    let mut router = Router::new();
    router.get("/", index_handler, "index");
    router.get("/user/:id", user_handler, "user");
    router.post("/user", user_register_handler, "user_register");
    router.get("/serialization", serialization_handler, "serialization");
    router.post(
        "/deserialization",
        deserialization_handler,
        "deserialization",
    );
    router.post("/upload", upload_handler, "upload");

    Iron::new(router).http("0.0.0.0:3000").unwrap();
}
