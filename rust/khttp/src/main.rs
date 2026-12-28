mod contract;

use khttp::{Headers, Method::*, RequestContext, Server, Status};
use std::io;

/// Response headers for JSON bodies. `Headers::new()` makes khttp emit one
/// `Date` header with the current time on every response.
fn json_headers() -> Headers<'static> {
    let mut headers = Headers::new();
    headers.add(Headers::CONTENT_TYPE, b"application/json");
    headers
}

fn empty_headers() -> &'static Headers<'static> {
    Headers::empty()
}

fn content_type(headers: &Headers) -> String {
    headers
        .get("Content-Type")
        .map(|value| String::from_utf8_lossy(value).into_owned())
        .unwrap_or_default()
}

fn read_body(ctx: &mut RequestContext) -> io::Result<Vec<u8>> {
    // BodyReader transparently handles both Content-Length and chunked
    // transfer encoding.
    ctx.body().vec()
}

fn main() {
    let mut app = Server::builder("0.0.0.0:3000").unwrap();

    app.route(Get, "/", |_, res| res.ok0(empty_headers()));
    app.route(Post, "/user", |_, res| res.ok0(empty_headers()));

    app.route(Get, "/user/:id", |ctx, res| {
        let id = ctx.params.get("id").unwrap_or("");
        match contract::user_id_from_path(id) {
            Some(id) => res.ok(&json_headers(), contract::user_json(&id)),
            None => res.send0(&Status::BAD_REQUEST, empty_headers()),
        }
    });

    app.route(Get, "/serialization", |ctx, res| {
        let query = ctx.uri.query().unwrap_or("");
        match contract::parse_seed_query(query) {
            Some(seed) => res.ok(&json_headers(), contract::serialization_json(&seed)),
            None => res.send0(&Status::BAD_REQUEST, empty_headers()),
        }
    });

    app.route(Post, "/deserialization", |mut ctx, res| {
        if !contract::is_json_content_type(&content_type(&ctx.headers)) {
            return res.send0(&Status::of(415), empty_headers());
        }
        if ctx.uri.query().is_some_and(|query| !query.is_empty()) {
            return res.send0(&Status::BAD_REQUEST, empty_headers());
        }
        let body = match read_body(&mut ctx) {
            Ok(body) => body,
            Err(_) => return res.send0(&Status::BAD_REQUEST, empty_headers()),
        };
        match contract::deserialize_summary(&body) {
            Some((count, checksum)) => {
                res.ok(&json_headers(), contract::summary_json(count, checksum))
            }
            None => res.send0(&Status::BAD_REQUEST, empty_headers()),
        }
    });

    app.route(Post, "/upload", |mut ctx, res| {
        let boundary = match contract::multipart_boundary(&content_type(&ctx.headers)) {
            Ok(boundary) => boundary,
            Err(contract::MediaTypeError::Unsupported) => {
                return res.send0(&Status::of(415), empty_headers());
            }
            Err(contract::MediaTypeError::BadRequest) => {
                return res.send0(&Status::BAD_REQUEST, empty_headers());
            }
        };
        let body = match read_body(&mut ctx) {
            Ok(body) => body,
            Err(_) => return res.send0(&Status::BAD_REQUEST, empty_headers()),
        };
        match contract::parse_upload(&body, &boundary) {
            Some(summary) => res.ok(&json_headers(), contract::upload_json(&summary)),
            None => res.send0(&Status::BAD_REQUEST, empty_headers()),
        }
    });

    // The `epoll` feature (and khttp 0.2's `clock_gettime`-based date module)
    // require a Unix target; the benchmark runs Linux on x86_64, where
    // `serve_epoll` is used. Other Unix platforms fall back to the portable
    // thread-pool `serve()` loop.
    #[cfg(all(target_os = "linux", target_pointer_width = "64"))]
    app.build().serve_epoll().unwrap();
    #[cfg(not(all(target_os = "linux", target_pointer_width = "64")))]
    app.build().serve().unwrap();
}
