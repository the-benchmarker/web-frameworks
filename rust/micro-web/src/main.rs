mod contract;

use bytes::Bytes;
use http::{Response, StatusCode, header::CONTENT_TYPE};
use http_body_util::BodyExt;
use micro_web::date::DateServiceDecorator;
use micro_web::extract::FromRequest;
use micro_web::responder::{self, Responder};
use micro_web::router::{Router, get, post};
use micro_web::{OptionReqBody, RequestContext, ResponseBody, Server};

/// Collect a request body while yielding between frames so micro-http's
/// bounded body channel can drain instead of deadlocking on large uploads.
struct YieldBytes(Bytes);

impl FromRequest for YieldBytes {
    type Output<'any> = YieldBytes;
    type Error = <Bytes as FromRequest>::Error;

    async fn from_request(
        _req: &RequestContext<'_, '_>,
        body: OptionReqBody,
    ) -> Result<Self::Output<'static>, Self::Error> {
        body.apply(|body| async move {
            let mut body = body;
            let mut bytes = Vec::new();
            while let Some(frame) = body.frame().await {
                let frame = frame?;
                if let Ok(data) = frame.into_data() {
                    bytes.extend_from_slice(&data);
                }
                tokio::task::yield_now().await;
            }
            Ok(YieldBytes(Bytes::from(bytes)))
        })
        .await
    }
}

fn json_response(body: String) -> Response<ResponseBody> {
    Response::builder()
        .status(StatusCode::OK)
        .header(CONTENT_TYPE, "application/json")
        .body(ResponseBody::once(Bytes::from(body)))
        .unwrap()
}

fn error_response(status: StatusCode) -> Response<ResponseBody> {
    Response::builder()
        .status(status)
        .body(ResponseBody::empty())
        .unwrap()
}

fn content_type(ctx: &RequestContext<'_, '_>) -> String {
    ctx.headers()
        .get(CONTENT_TYPE)
        .and_then(|value| value.to_str().ok())
        .unwrap_or("")
        .to_owned()
}

async fn index() -> Response<ResponseBody> {
    error_response(StatusCode::OK)
}

async fn user_register() -> Response<ResponseBody> {
    error_response(StatusCode::OK)
}

async fn user(ctx: &RequestContext<'_, '_>) -> Response<ResponseBody> {
    let id = ctx.path_params().get("id").unwrap_or("");
    match contract::user_id_from_path(id) {
        Some(id) => json_response(contract::user_json(&id)),
        None => error_response(StatusCode::BAD_REQUEST),
    }
}

async fn serialization(ctx: &RequestContext<'_, '_>) -> Response<ResponseBody> {
    let query = ctx.uri().query().unwrap_or("");
    match contract::parse_seed_query(query) {
        Some(seed) => json_response(contract::serialization_json(&seed)),
        None => error_response(StatusCode::BAD_REQUEST),
    }
}

async fn deserialize(ctx: &RequestContext<'_, '_>, body: YieldBytes) -> Response<ResponseBody> {
    if !contract::is_json_content_type(&content_type(ctx)) {
        return error_response(StatusCode::UNSUPPORTED_MEDIA_TYPE);
    }
    if ctx.uri().query().is_some_and(|query| !query.is_empty()) {
        return error_response(StatusCode::BAD_REQUEST);
    }
    match contract::deserialize_summary(&body.0) {
        Some((count, checksum)) => json_response(contract::summary_json(count, checksum)),
        None => error_response(StatusCode::BAD_REQUEST),
    }
}

async fn upload(ctx: &RequestContext<'_, '_>, body: YieldBytes) -> Response<ResponseBody> {
    let boundary = match contract::multipart_boundary(&content_type(ctx)) {
        Ok(boundary) => boundary,
        Err(contract::MediaTypeError::Unsupported) => {
            return error_response(StatusCode::UNSUPPORTED_MEDIA_TYPE);
        }
        Err(contract::MediaTypeError::BadRequest) => {
            return error_response(StatusCode::BAD_REQUEST);
        }
    };
    match contract::parse_upload(&body.0, &boundary) {
        Some(summary) => json_response(contract::upload_json(&summary)),
        None => error_response(StatusCode::BAD_REQUEST),
    }
}

async fn default_handler() -> impl Responder {
    responder::NotFound
}

#[tokio::main]
async fn main() {
    let router = Router::builder()
        .route("/", get(index))
        .route("/user", post(user_register))
        .route("/user/{id}", get(user))
        .route("/serialization", get(serialization))
        .route("/deserialization", post(deserialize))
        .route("/upload", post(upload))
        // Adds one current `Date` header to every response; micro-http does
        // not emit one itself.
        .with_global_decorator(DateServiceDecorator)
        .build();

    Server::builder()
        .router(router)
        .bind("0.0.0.0:3000")
        .default_handler(default_handler)
        .build()
        .unwrap()
        .start()
        .await;
}
