use rama::{
    Layer,
    graceful::WeakScope,
    http::{
        BodyExtractExt, Request, StatusCode, header,
        headers::DateNow,
        layer::{error_handling::ErrorHandlerLayer, set_header::SetResponseHeaderLayer},
        mime,
        server::HttpServer,
        service::web::{
            Router,
            extract::{FromRequest, Multipart, Path, Query},
            response::{IntoResponse, Json, Result},
        },
    },
    layer::ArcLayer,
    utils::{
        byte_set::{set_ascii_alphanum, set_each},
        str::{ends_with_ignore_ascii_case, smol_str::SmolStr},
    },
};
use serde::{
    Deserialize, Deserializer, Serialize,
    de::{MapAccess, Visitor, value::MapAccessDeserializer},
};
use sha2::{Digest, Sha256};
use std::{fmt, marker::PhantomData};

#[tokio::main]
async fn main() -> Result<(), rama::error::BoxError> {
    let router = Router::new()
        .with_get("/", StatusCode::OK)
        .with_post("/user", StatusCode::OK)
        .with_get("/user/{id}", user)
        .with_get("/serialization", serialize)
        .with_post("/deserialization", deserialize)
        .with_post("/upload", upload);

    let app = (
        ArcLayer::new(),
        SetResponseHeaderLayer::<DateNow>::overriding_default_typed(),
        ErrorHandlerLayer::new(),
    )
        .into_layer(router);

    HttpServer::new_http1(WeakScope::detached())
        .listen("0.0.0.0:3000", app)
        .await
}

#[derive(Deserialize, Serialize)]
struct User {
    id: SmolStr,
}

async fn user(Path(user): Path<User>) -> Result<Json<User>> {
    if user.id.len() != 8 || !user.id.bytes().all(|b| b.is_ascii_digit()) {
        return Err(StatusCode::BAD_REQUEST.into());
    }
    Ok(Json(user))
}

#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
struct Seed {
    seed: SmolStr,
}

async fn serialize(Query(input): Query<Seed>) -> Result<impl IntoResponse> {
    if input.seed.len() != 8 || !input.seed.bytes().all(|b| b.is_ascii_lowercase()) {
        return Err(StatusCode::BAD_REQUEST.into());
    }
    Ok(Json(&[&input; 100][..]).into_response())
}

// Serde structs also accept positional arrays. Both levels here require objects.
struct Object<T>(T);

impl<'de, T: Deserialize<'de>> Deserialize<'de> for Object<T> {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        struct ObjectVisitor<T>(PhantomData<T>);

        impl<'de, T: Deserialize<'de>> Visitor<'de> for ObjectVisitor<T> {
            type Value = Object<T>;

            fn expecting(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
                f.write_str("a JSON object")
            }

            fn visit_map<M: MapAccess<'de>>(self, map: M) -> Result<Self::Value, M::Error> {
                T::deserialize(MapAccessDeserializer::new(map)).map(Object)
            }
        }

        deserializer.deserialize_map(ObjectVisitor(PhantomData))
    }
}

#[derive(Deserialize)]
struct Payload {
    items: Vec<Object<Item>>,
}

#[derive(Deserialize)]
struct Item {
    id: f64,
}

#[derive(Serialize)]
struct Summary {
    count: usize,
    checksum: u32,
}

async fn deserialize(req: Request) -> Result<Json<Summary>> {
    let media = header::content_type::parse_essence(req.headers().get_all(header::CONTENT_TYPE))
        .ok_or(StatusCode::UNSUPPORTED_MEDIA_TYPE)?;
    if !media.eq_ignore_ascii_case("application/json")
        && !media.eq_ignore_ascii_case("text/x-json")
        && !media.eq_ignore_ascii_case("application/jsonrequest")
        && !ends_with_ignore_ascii_case(media, "+json")
    {
        return Err(StatusCode::UNSUPPORTED_MEDIA_TYPE.into());
    }
    if req.uri().query().is_some_and(|q| !q.is_empty()) {
        return Err(StatusCode::BAD_REQUEST.into());
    }

    let Object(Payload { items }) = req
        .try_into_json()
        .await
        .map_err(|_| StatusCode::BAD_REQUEST)?;
    let count = items.len();
    if count != 100 {
        return Err(StatusCode::BAD_REQUEST.into());
    }
    let mut checksum = 0;
    for Object(Item { id }) in items {
        if !(0.0..=1_000_000.0).contains(&id) || id.fract() != 0.0 {
            return Err(StatusCode::BAD_REQUEST.into());
        }
        checksum += id as u32;
    }
    Ok(Json(Summary { count, checksum }))
}

struct StrictMultipart(Multipart);

impl FromRequest for StrictMultipart {
    type Rejection = StatusCode;

    async fn from_request(req: Request) -> Result<Self, Self::Rejection> {
        // RFC 2046 §5.1.1 narrows the printable ASCII accepted by Rama 0.5.
        const BCHARS: [bool; 256] = set_each(set_ascii_alphanum([false; 256]), b"'()+_,-./:=? ");

        let (parts, body) = req.into_parts();
        let media =
            header::content_type::parse_mime_type(parts.headers.get_all(header::CONTENT_TYPE))
                .filter(|m| m.essence_str() == mime::MULTIPART_FORM_DATA.as_ref())
                .ok_or(StatusCode::UNSUPPORTED_MEDIA_TYPE)?;
        let boundary = media
            .get_param(mime::BOUNDARY)
            .ok_or(StatusCode::BAD_REQUEST)?;
        let b = boundary.as_str();
        if media.get_param("boundary*").is_some()
            || b.is_empty()
            || b.len() > 70
            || b.ends_with(' ')
            || !b.bytes().all(|c| BCHARS[c as usize])
        {
            return Err(StatusCode::BAD_REQUEST);
        }

        Ok(Self(Multipart::from_body(body, boundary.as_str())))
    }
}

#[derive(Serialize)]
struct Upload {
    first_byte: Option<u8>,
    last_byte: Option<u8>,
    #[serde(with = "rama::utils::bytes::serde_hex")]
    checksum: [u8; 32],
}

async fn upload(StrictMultipart(mut form): StrictMultipart) -> Result<Json<Upload>> {
    let mut result = None;
    while let Some(mut field) = form.next_field().await? {
        if field.name() != Some("file") || field.file_name() == Some("") {
            continue;
        }
        if field.file_name().is_none() || result.is_some() {
            return Err(StatusCode::BAD_REQUEST.into());
        }

        let mut hash = Sha256::new();
        let mut first_byte = None;
        let mut last_byte = None;
        while let Some(chunk) = field.chunk().await? {
            if !chunk.is_empty() {
                first_byte = first_byte.or_else(|| chunk.first().copied());
                last_byte = chunk.last().copied();
                hash.update(&chunk);
            }
        }
        result = Some(Upload {
            first_byte,
            last_byte,
            checksum: hash.finalize().into(),
        });
    }
    result
        .map(Json)
        .ok_or_else(|| StatusCode::BAD_REQUEST.into())
}
