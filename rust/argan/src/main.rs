mod contract;

use argan::{
    Resource, Server,
    body::{Body, Bytes},
    handler::HandlerSetter,
    http::{HeaderValue, Method, StatusCode, header::CONTENT_TYPE},
    request::{FromRequest, RequestHead, RequestHeadParts},
    response::{Response, ResponseError},
};
use futures_util::StreamExt;
use hyper_util::{rt::TokioExecutor, server::conn::auto::Builder};

async fn index() -> StatusCode {
    StatusCode::OK
}

async fn post_user() -> StatusCode {
    StatusCode::OK
}

fn bad_request() -> ResponseError {
    ResponseError::from(StatusCode::BAD_REQUEST)
}

fn unsupported_media_type() -> ResponseError {
    ResponseError::from(StatusCode::UNSUPPORTED_MEDIA_TYPE)
}

fn json_response(body: String) -> Response {
    let mut response = Response::new(Body::from(body));
    response
        .headers_mut()
        .insert(CONTENT_TYPE, HeaderValue::from_static("application/json"));
    response
}

async fn get_user(head: RequestHead) -> Result<Response, ResponseError> {
    // Argan matches on the raw path, so the parameter is still
    // percent-encoded and must be decoded before validation.
    let raw = head.path_params_as::<String>().map_err(|_| bad_request())?;
    let id = percent_encoding::percent_decode_str(&raw).decode_utf8_lossy();
    if !contract::valid_id(&id) {
        return Err(bad_request());
    }
    // The ID is validated ASCII digits, so it needs no JSON escaping.
    Ok(json_response(format!("{{\"id\":\"{id}\"}}")))
}

async fn serialization(head: RequestHead) -> Result<Response, ResponseError> {
    let query = head.uri_ref().query().unwrap_or("");
    let Some(seed) = contract::parse_seed_query(query) else {
        return Err(bad_request());
    };
    // The seed is validated lowercase ASCII letters, so it needs no escaping.
    let mut body = String::with_capacity(2 + contract::ITEM_COUNT * (seed.len() + 12));
    body.push('[');
    for index in 0..contract::ITEM_COUNT {
        if index > 0 {
            body.push(',');
        }
        body.push_str("{\"seed\":\"");
        body.push_str(&seed);
        body.push_str("\"}");
    }
    body.push(']');
    Ok(json_response(body))
}

/// Extractor collecting the request body into memory.
struct RawBody(Bytes);

impl FromRequest for RawBody {
    type Error = ResponseError;

    async fn from_request(
        _head_parts: &mut RequestHeadParts,
        body: Body,
    ) -> Result<Self, Self::Error> {
        use http_body_util::BodyExt;

        let collected = body.collect().await.map_err(|_| bad_request())?;
        Ok(RawBody(collected.to_bytes()))
    }
}

async fn deserialization(head: RequestHead, body: RawBody) -> Result<Response, ResponseError> {
    let content_type = head
        .headers_ref()
        .get(CONTENT_TYPE)
        .and_then(|value| value.to_str().ok())
        .unwrap_or("");
    // Check the media type before parsing the body.
    if !contract::is_json_content_type(content_type) {
        return Err(unsupported_media_type());
    }
    if head
        .uri_ref()
        .query()
        .is_some_and(|query| !query.is_empty())
    {
        return Err(bad_request());
    }
    match contract::deserialize_body(&body.0) {
        Some((count, checksum)) => Ok(json_response(format!(
            "{{\"count\":{count},\"checksum\":{checksum}}}"
        ))),
        None => Err(bad_request()),
    }
}

/// Extractor validating the multipart request and hashing the uploaded file.
///
/// Argan's own `MultipartForm` extractor maps a missing or unsupported
/// media type to 400, while the v2 contract requires 415, so the media type
/// and boundary are validated here before streaming parts through multer
/// (the same engine argan's multipart extractor uses).
struct Upload((Option<u8>, Option<u8>, String));

impl FromRequest for Upload {
    type Error = ResponseError;

    async fn from_request(
        head_parts: &mut RequestHeadParts,
        body: Body,
    ) -> Result<Self, Self::Error> {
        let content_type = head_parts
            .headers
            .get(CONTENT_TYPE)
            .and_then(|value| value.to_str().ok())
            .unwrap_or("");
        // Check the media type before parsing the body.
        if contract::media_essence(content_type) != "multipart/form-data" {
            return Err(unsupported_media_type());
        }
        let boundary = content_type
            .parse::<mime::Mime>()
            .ok()
            .and_then(|content_type| {
                content_type
                    .get_param(mime::BOUNDARY)
                    .map(|param| param.as_str().to_string())
            })
            .filter(|boundary| contract::valid_boundary(boundary));
        let Some(boundary) = boundary else {
            return Err(bad_request());
        };

        let stream = http_body_util::BodyStream::new(body)
            .map(|frame| frame.map(|frame| frame.into_data().unwrap_or_default()));
        let mut multipart = multer::Multipart::new(stream, boundary);
        let mut file = None;
        while let Some(field) = multipart.next_field().await.map_err(|_| bad_request())? {
            // Unconsumed fields are drained automatically when advancing.
            if field.name() != Some("file") {
                continue;
            }
            match field.file_name() {
                // An unselected file input (`filename=""`) is ignored.
                Some("") => continue,
                // A text field named `file` is not an uploaded file.
                None => return Err(bad_request()),
                Some(_) => {}
            }
            if file.is_some() {
                return Err(bad_request());
            }
            let mut hash = contract::FileHash::new();
            let mut field = field;
            while let Some(chunk) = field.chunk().await.map_err(|_| bad_request())? {
                hash.update(&chunk);
            }
            file = Some(hash.finish());
        }

        let Some(result) = file else {
            return Err(bad_request());
        };
        Ok(Upload(result))
    }
}

async fn upload(upload: Upload) -> Result<Response, ResponseError> {
    let (first_byte, last_byte, checksum) = upload.0;
    Ok(json_response(contract::upload_json(
        first_byte, last_byte, &checksum,
    )))
}

#[tokio::main]
async fn main() {
    let mut root = Resource::new("/");
    root.set_handler_for(Method::GET.to(index));

    let user = root.subresource_mut("/user");
    user.set_handler_for(Method::POST.to(post_user));
    user.subresource_mut("/{id}")
        .set_handler_for(Method::GET.to(get_user));

    root.subresource_mut("/serialization")
        .set_handler_for(Method::GET.to(serialization));
    root.subresource_mut("/deserialization")
        .set_handler_for(Method::POST.to(deserialization));
    root.subresource_mut("/upload")
        .set_handler_for(Method::POST.to(upload));

    let arc_service = root.into_arc_service();
    let connection_builder = Builder::new(TokioExecutor::new());

    let port = std::env::var("PORT")
        .ok()
        .and_then(|port| port.parse::<u16>().ok())
        .unwrap_or(3000);

    Server::new(connection_builder)
        .serve(arc_service, format!("0.0.0.0:{port}"))
        .await
        .unwrap();
}
