mod contract;

use hyperlane::*;
use serde::Serialize;

#[derive(Serialize)]
struct UserResponse<'a> {
    id: &'a str,
}

#[derive(Clone, Copy, Serialize)]
struct Seed<'a> {
    seed: &'a str,
}

/// Builds the server configuration.
///
/// `TCP_NODELAY` is enabled: the responses are small and are written one
/// after the other, so the Nagle algorithm would delay the second write for
/// no gain. The server speaks plain HTTP/1 on port 3000 with no TLS, no
/// compression, and no request logging.
fn init_server_config() -> ServerConfig {
    let mut server_config: ServerConfig = ServerConfig::default();
    server_config.set_address(Server::format_bind_address(DEFAULT_HOST, 3000));
    server_config.set_nodelay(Some(true));
    server_config
}

/// Builds the request configuration. `low_security` leaves the request body
/// limit unlimited, which accommodates the load payloads.
fn init_request_config() -> RequestConfig {
    RequestConfig::low_security()
}

/// Responds with a JSON body and the `application/json` content type.
fn respond_json(ctx: &mut Context, value: &impl Serialize) {
    match serde_json::to_string(value) {
        Ok(body) => {
            let response = ctx.get_mut_response();
            response.set_status_code(200);
            response.set_header("content-type", "application/json");
            response.set_body(body);
        }
        Err(_) => {
            ctx.get_mut_response().set_status_code(500);
        }
    }
}

/// Marks the route as matched so the response middleware can answer unmatched
/// paths with 404 instead of the default 200.
fn mark_handled(ctx: &mut Context) {
    ctx.set_attribute("handled", true);
}

fn method_is(ctx: &Context, get: bool) -> bool {
    let method = ctx.get_request().get_method();
    if get {
        method.is_get()
    } else {
        method.is_post()
    }
}

fn not_found(ctx: &mut Context) {
    ctx.get_mut_response().set_status_code(404);
}

/// The route that answers `GET /`.
#[route("/")]
struct Index;

impl ServerHook for Index {
    async fn new(_: &mut Stream, _: &mut Context) -> Self {
        Self
    }

    async fn handle(self, _: &mut Stream, ctx: &mut Context) -> Status {
        mark_handled(ctx);
        if method_is(ctx, true) {
            ctx.get_mut_response().set_status_code(200);
        } else {
            not_found(ctx);
        }
        Status::Continue
    }
}

/// The route that answers `POST /user`.
#[route("/user")]
struct User;

impl ServerHook for User {
    async fn new(_: &mut Stream, _: &mut Context) -> Self {
        Self
    }

    async fn handle(self, _: &mut Stream, ctx: &mut Context) -> Status {
        mark_handled(ctx);
        if method_is(ctx, false) {
            ctx.get_mut_response().set_status_code(200);
        } else {
            not_found(ctx);
        }
        Status::Continue
    }
}

/// The route that answers `GET /user/{id}` with the eight-digit ID as JSON.
#[route("/user/{id}")]
struct UserId;

impl ServerHook for UserId {
    async fn new(_: &mut Stream, _: &mut Context) -> Self {
        Self
    }

    async fn handle(self, _: &mut Stream, ctx: &mut Context) -> Status {
        mark_handled(ctx);
        if !method_is(ctx, true) {
            not_found(ctx);
            return Status::Continue;
        }
        // Route parameters are captured without percent-decoding.
        let id = ctx
            .try_get_route_param("id")
            .and_then(|raw| contract::user_id(&raw));
        match id {
            Some(id) => respond_json(ctx, &UserResponse { id: &id }),
            None => {
                ctx.get_mut_response().set_status_code(400);
            }
        }
        Status::Continue
    }
}

/// The route that answers `GET /serialization?seed=...` with 100 seed objects.
#[route("/serialization")]
struct Serialization;

impl ServerHook for Serialization {
    async fn new(_: &mut Stream, _: &mut Context) -> Self {
        Self
    }

    async fn handle(self, _: &mut Stream, ctx: &mut Context) -> Status {
        mark_handled(ctx);
        if !method_is(ctx, true) {
            not_found(ctx);
            return Status::Continue;
        }
        // hyperlane's query map stores raw, undecoded names and values, so the
        // strict single-parameter check runs on the raw request target.
        let query = ctx
            .get_request_target()
            .and_then(|target| target.split_once('?').map(|(_, query)| query.to_owned()))
            .unwrap_or_default();
        match contract::serialization_seed(&query) {
            Some(seed) => {
                let items: Vec<Seed> = (0..100).map(|_| Seed { seed: &seed }).collect();
                respond_json(ctx, &items);
            }
            None => {
                ctx.get_mut_response().set_status_code(400);
            }
        }
        Status::Continue
    }
}

/// The route that answers `POST /deserialization` with count and checksum.
#[route("/deserialization")]
struct Deserialization;

impl ServerHook for Deserialization {
    async fn new(_: &mut Stream, _: &mut Context) -> Self {
        Self
    }

    async fn handle(self, _: &mut Stream, ctx: &mut Context) -> Status {
        mark_handled(ctx);
        if !method_is(ctx, false) {
            not_found(ctx);
            return Status::Continue;
        }
        let (content_type, body, has_query) = {
            let request = ctx.get_request();
            let content_type = request
                .try_get_header_front("content-type")
                .unwrap_or_default();
            let has_query = ctx.get_request_target().is_some_and(|target| {
                target
                    .split_once('?')
                    .is_some_and(|(_, query)| !query.is_empty())
            });
            (content_type, request.get_body().to_vec(), has_query)
        };
        // The media type is checked before the body is parsed: an unsupported
        // type returns 415 even when the body is malformed.
        let result = if !contract::is_json_media_type(&content_type) {
            Err(415usize)
        } else if has_query {
            Err(400usize)
        } else {
            contract::deserialize_summary(&body).ok_or(400usize)
        };
        match result {
            Ok(summary) => respond_json(ctx, &summary),
            Err(status) => {
                ctx.get_mut_response().set_status_code(status);
            }
        }
        Status::Continue
    }
}

/// The route that answers `POST /upload` with the uploaded file's byte samples
/// and SHA-256 digest.
#[route("/upload")]
struct Upload;

impl ServerHook for Upload {
    async fn new(_: &mut Stream, _: &mut Context) -> Self {
        Self
    }

    async fn handle(self, _: &mut Stream, ctx: &mut Context) -> Status {
        mark_handled(ctx);
        if !method_is(ctx, false) {
            not_found(ctx);
            return Status::Continue;
        }
        let (content_type, body) = {
            let request = ctx.get_request();
            (
                request
                    .try_get_header_front("content-type")
                    .unwrap_or_default(),
                request.get_body().to_vec(),
            )
        };
        match contract::upload_summary(&content_type, &body) {
            Ok(summary) => respond_json(ctx, &summary),
            Err(status) => {
                ctx.get_mut_response().set_status_code(status);
            }
        }
        Status::Continue
    }
}

/// The response middleware that writes the response onto the stream.
///
/// Every route fills the response and leaves the write to this middleware, so
/// the response is built and sent exactly once per request. It also answers
/// unmatched paths with 404 (the framework default is 200) and adds the
/// `Date` header that hyperlane does not send itself.
#[response_middleware]
struct Send;

impl ServerHook for Send {
    async fn new(_: &mut Stream, _: &mut Context) -> Self {
        Self
    }

    async fn handle(self, stream: &mut Stream, ctx: &mut Context) -> Status {
        if ctx.try_get_attribute::<bool, _>("handled") != Some(true) {
            not_found(ctx);
        }
        ctx.get_mut_response()
            .set_header("date", contract::http_date_now());
        let data: Vec<u8> = ctx.get_mut_response().build();
        if stream.try_send(data).await.is_err() {
            stream.set_closed(true);
            return Status::Reject;
        }
        Status::Continue
    }
}

/// Starts the server and serves until it is shut down.
#[hyperlane(server: Server)]
#[tokio::main]
async fn main() {
    server
        .server_config(init_server_config())
        .request_config(init_request_config())
        .run()
        .await
        .unwrap()
        .wait()
        .await;
}
