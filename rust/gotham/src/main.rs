mod contract;

use futures_util::StreamExt;
use gotham::{
    handler::HandlerError,
    helpers::http::{
        Body,
        response::{create_empty_response, create_response},
    },
    http::{HeaderMap, Response, StatusCode, Uri, header::CONTENT_TYPE},
    http_body_util::BodyStream,
    mime,
    prelude::*,
    router::build_simple_router,
    state::State,
};
use serde::Deserialize;

fn main() {
    let port = std::env::var("PORT")
        .ok()
        .and_then(|port| port.parse::<u16>().ok())
        .unwrap_or(3000);
    // `gotham::start` requires a `'static` address; the server runs for the
    // lifetime of the process, so leaking this small string is fine.
    let addr: &'static str = Box::leak(format!("0.0.0.0:{port}").into_boxed_str());
    let router = build_simple_router(|route| {
        route.get("/").to_async_borrowing(index);
        route.post("/user").to_async_borrowing(post_user);
        route
            .get("/user/:id")
            .with_path_extractor::<PathExtractor>()
            .to_async_borrowing(get_user);
        route
            .get("/serialization")
            .to_async_borrowing(serialization);
        route
            .post("/deserialization")
            .to_async_borrowing(deserialization);
        route.post("/upload").to_async_borrowing(upload);
    });

    gotham::start(addr, router).expect("Failed to start gotham");
}

fn json_response(state: &State, body: String) -> Response<Body> {
    create_response(state, StatusCode::OK, mime::APPLICATION_JSON, body)
}

fn error_response(state: &State, status: StatusCode) -> Response<Body> {
    create_response(state, status, mime::TEXT_PLAIN, "error")
}

async fn index(state: &mut State) -> Result<impl IntoResponse + use<>, HandlerError> {
    Ok(create_empty_response(state, StatusCode::OK))
}

async fn post_user(state: &mut State) -> Result<impl IntoResponse + use<>, HandlerError> {
    Ok(create_empty_response(state, StatusCode::OK))
}

#[derive(Deserialize, StateData, StaticResponseExtender)]
struct PathExtractor {
    id: String,
}

async fn get_user(state: &mut State) -> Result<impl IntoResponse + use<>, HandlerError> {
    // Gotham percent-decodes path segments before extraction.
    let id = PathExtractor::take_from(state).id;
    if !contract::valid_id(&id) {
        return Ok(error_response(state, StatusCode::BAD_REQUEST));
    }
    // The ID is validated ASCII digits, so it needs no JSON escaping.
    Ok(json_response(state, format!("{{\"id\":\"{id}\"}}")))
}

async fn serialization(state: &mut State) -> Result<impl IntoResponse + use<>, HandlerError> {
    let query = state.borrow::<Uri>().query().unwrap_or("").to_owned();
    let Some(seed) = contract::parse_seed_query(&query) else {
        return Ok(error_response(state, StatusCode::BAD_REQUEST));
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
    Ok(json_response(state, body))
}

async fn deserialization(state: &mut State) -> Result<impl IntoResponse + use<>, HandlerError> {
    use gotham::http_body_util::BodyExt;

    let content_type = state
        .borrow::<HeaderMap>()
        .get(CONTENT_TYPE)
        .and_then(|value| value.to_str().ok())
        .unwrap_or("")
        .to_owned();
    // Check the media type before parsing the body.
    if !contract::is_json_content_type(&content_type) {
        return Ok(error_response(state, StatusCode::UNSUPPORTED_MEDIA_TYPE));
    }
    if state
        .borrow::<Uri>()
        .query()
        .is_some_and(|query| !query.is_empty())
    {
        return Ok(error_response(state, StatusCode::BAD_REQUEST));
    }
    let body = state.take::<Body>();
    let collected = match body.collect().await {
        Ok(collected) => collected.to_bytes(),
        Err(_) => return Ok(error_response(state, StatusCode::BAD_REQUEST)),
    };
    match contract::deserialize_body(&collected) {
        Some((count, checksum)) => Ok(json_response(
            state,
            format!("{{\"count\":{count},\"checksum\":{checksum}}}"),
        )),
        None => Ok(error_response(state, StatusCode::BAD_REQUEST)),
    }
}

async fn upload(state: &mut State) -> Result<impl IntoResponse + use<>, HandlerError> {
    let content_type = state
        .borrow::<HeaderMap>()
        .get(CONTENT_TYPE)
        .and_then(|value| value.to_str().ok())
        .unwrap_or("")
        .to_owned();
    // Check the media type before parsing the body.
    if contract::media_essence(&content_type) != "multipart/form-data" {
        return Ok(error_response(state, StatusCode::UNSUPPORTED_MEDIA_TYPE));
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
        return Ok(error_response(state, StatusCode::BAD_REQUEST));
    };

    // Gotham has no multipart facility, so the parts are streamed through
    // multer, the same engine other Rust ecosystems use for multipart.
    let body = state.take::<Body>();
    let stream =
        BodyStream::new(body).map(|frame| frame.map(|frame| frame.into_data().unwrap_or_default()));
    let mut multipart = multer::Multipart::new(stream, boundary);
    let mut file = None;
    loop {
        let field = match multipart.next_field().await {
            Ok(Some(field)) => field,
            Ok(None) => break,
            Err(_) => return Ok(error_response(state, StatusCode::BAD_REQUEST)),
        };
        // Unconsumed fields are drained automatically when advancing.
        if field.name() != Some("file") {
            continue;
        }
        match field.file_name() {
            // An unselected file input (`filename=""`) is ignored.
            Some("") => continue,
            // A text field named `file` is not an uploaded file.
            None => return Ok(error_response(state, StatusCode::BAD_REQUEST)),
            Some(_) => {}
        }
        if file.is_some() {
            return Ok(error_response(state, StatusCode::BAD_REQUEST));
        }
        let mut hash = contract::FileHash::new();
        let mut field = field;
        loop {
            match field.chunk().await {
                Ok(Some(chunk)) => hash.update(&chunk),
                Ok(None) => break,
                Err(_) => return Ok(error_response(state, StatusCode::BAD_REQUEST)),
            }
        }
        file = Some(hash.finish());
    }

    let Some((first_byte, last_byte, checksum)) = file else {
        return Ok(error_response(state, StatusCode::BAD_REQUEST));
    };
    Ok(json_response(
        state,
        contract::upload_json(first_byte, last_byte, &checksum),
    ))
}
