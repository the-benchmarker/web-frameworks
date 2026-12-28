mod contract;

use std::io::{Read, Write};

use nickel::*;

/// Keep Nickel's default error responses without its direct error logging.
fn handle_error<D>(err: &mut NickelError<D>, _request: &mut Request<D>) -> Action {
    if let Some(ref mut response) = err.stream {
        let message: &[u8] = match response.status() {
            status::StatusCode::NotFound => b"Not Found",
            status::StatusCode::BadRequest => b"Bad Request",
            _ => b"Internal Server Error",
        };
        let _ = response.write_all(message);
    }
    Halt(())
}

fn content_type(request: &Request) -> String {
    request
        .origin
        .headers
        .get_raw("Content-Type")
        .and_then(|values| values.first())
        .map(|value| String::from_utf8_lossy(value).into_owned())
        .unwrap_or_default()
}

fn query_string<'a>(request: &'a Request<'_, '_>) -> &'a str {
    match &request.origin.uri {
        hyper::uri::RequestUri::AbsolutePath(path) => {
            path.split_once('?').map(|(_, query)| query).unwrap_or("")
        }
        _ => "",
    }
}

fn read_body(request: &mut Request) -> Vec<u8> {
    let mut body = Vec::new();
    // hyper 0.10 de-chunks request bodies transparently.
    let _ = request.origin.read_to_end(&mut body);
    body
}

fn main() {
    let mut server = Nickel::new();
    server.options = Options::default().output_on_listen(false);
    let error_handler: fn(&mut NickelError<()>, &mut Request<()>) -> Action = handle_error;
    server.handle_error(error_handler);

    server.get("/", middleware!(""));
    server.post("/user", middleware!(""));

    server.get(
        "/user/:id",
        middleware! {|request, mut response| {
            let id = request.param("id").unwrap_or("");
            match contract::user_id_from_path(id) {
                Some(id) => {
                    response.set(MediaType::Json);
                    contract::user_json(&id)
                }
                None => {
                    *response.status_mut() = status::StatusCode::BadRequest;
                    String::new()
                }
            }
        }},
    );

    server.get(
        "/serialization",
        middleware! {|request, mut response| {
            match contract::parse_seed_query(query_string(request)) {
                Some(seed) => {
                    response.set(MediaType::Json);
                    contract::serialization_json(&seed)
                }
                None => {
                    *response.status_mut() = status::StatusCode::BadRequest;
                    String::new()
                }
            }
        }},
    );

    server.post(
        "/deserialization",
        middleware! {|request, mut response| {
            let body = read_body(request);
            let content_type = content_type(request);
            if !contract::is_json_content_type(&content_type) {
                *response.status_mut() = status::StatusCode::UnsupportedMediaType;
                String::new()
            } else if !query_string(request).is_empty() {
                *response.status_mut() = status::StatusCode::BadRequest;
                String::new()
            } else {
                match contract::deserialize_summary(&body) {
                    Some((count, checksum)) => {
                        response.set(MediaType::Json);
                        contract::summary_json(count, checksum)
                    }
                    None => {
                        *response.status_mut() = status::StatusCode::BadRequest;
                        String::new()
                    }
                }
            }
        }},
    );

    server.post(
        "/upload",
        middleware! {|request, mut response| {
            let body = read_body(request);
            match contract::multipart_boundary(&content_type(request)) {
                Err(contract::MediaTypeError::Unsupported) => {
                    *response.status_mut() = status::StatusCode::UnsupportedMediaType;
                    String::new()
                }
                Err(contract::MediaTypeError::BadRequest) => {
                    *response.status_mut() = status::StatusCode::BadRequest;
                    String::new()
                }
                Ok(boundary) => {
                    match contract::parse_upload(&body, &boundary) {
                        Some(summary) => {
                            response.set(MediaType::Json);
                            contract::upload_json(&summary)
                        }
                        None => {
                            *response.status_mut() = status::StatusCode::BadRequest;
                            String::new()
                        }
                    }
                }
            }
        }},
    );

    server.listen("0.0.0.0:3000").unwrap();
}
