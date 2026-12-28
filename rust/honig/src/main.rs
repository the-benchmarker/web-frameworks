//! The six routes of SCENARIO.md served by Honig on hyper: one tokio runtime and one `SO_REUSEPORT` listener per core.

use std::net::SocketAddr;

use honig::{ApiError, http};
use hyper_util::rt::TokioIo;
use hyper_util::service::TowerToHyperService;
use sha2::{Digest, Sha256};
use socket2::{Domain, Protocol, Socket, Type};

mod api;

use api::{operations as ops, types};

/// The seed of `/serialization`: each of the 100 objects shares it instead of copying it.
pub type SeedText = std::sync::Arc<str>;

#[derive(Clone)]
struct Benchmark;

impl api::Api for Benchmark {
    async fn root(&self, _: ops::root::Request) -> Result<ops::root::Response, ApiError> {
        Ok(ops::root::Response::Ok)
    }

    async fn user(&self, req: ops::user::Request) -> Result<ops::user::Response, ApiError> {
        Ok(ops::user::Response::Ok(types::UserOk::new(
            req.params.id.into_inner(),
        )))
    }

    async fn create_user(
        &self,
        _: ops::create_user::Request,
    ) -> Result<ops::create_user::Response, ApiError> {
        Ok(ops::create_user::Response::Ok)
    }

    async fn serialization(
        &self,
        req: ops::serialization::Request,
    ) -> Result<ops::serialization::Response, ApiError> {
        let seed: SeedText = req.params.query.seed.into_inner().into();
        Ok(ops::serialization::Response::Ok(vec![
            types::Seed::new(seed);
            100
        ]))
    }

    async fn deserialization(
        &self,
        req: ops::deserialization::Request,
    ) -> Result<ops::deserialization::Response, ApiError> {
        let items = req.params.body.items.into_inner();
        let checksum = items.iter().map(|item| item.id.get()).sum();
        Ok(ops::deserialization::Response::Ok(
            types::DeserializationOk {
                count: items.len() as i64,
                checksum,
            },
        ))
    }

    async fn upload(&self, req: ops::upload::Request) -> Result<ops::upload::Response, ApiError> {
        // A part with an empty filename is a file input left unselected; one without a filename is a text field.
        let mut files = req
            .params
            .body
            .file
            .into_iter()
            .filter(|part| part.filename.as_deref() != Some(""));
        let (Some(file), None) = (files.next(), files.next()) else {
            return Ok(ops::upload::Response::BadRequest);
        };
        if file.filename.is_none() {
            return Ok(ops::upload::Response::BadRequest);
        }
        let bytes = file.bytes;
        Ok(ops::upload::Response::Ok(types::UploadOk {
            first_byte: bytes.first().map(|&byte| i64::from(byte)),
            last_byte: bytes.last().map(|&byte| i64::from(byte)),
            checksum: format!("{:x}", Sha256::digest(&bytes)),
        }))
    }
}

/// Sends the `+json` types and the legacy JSON aliases of SCENARIO.md as `application/json`, and a body without a `Content-Type` as one of
/// a type no route accepts, so it is refused with 415.
fn media_aliases<B>(mut req: http::Request<B>) -> http::Request<B> {
    let content_type = req.headers().get(http::header::CONTENT_TYPE);
    let alias = match content_type.and_then(|value| value.to_str().ok()) {
        Some(value) => {
            let essence = value.split(';').next().unwrap_or_default().trim();
            let is_json_suffix = essence.len() > 5
                && essence[essence.len() - 5..].eq_ignore_ascii_case("+json")
                && essence[..essence.len() - 5].contains('/');
            essence.eq_ignore_ascii_case("application/json")
                || essence.eq_ignore_ascii_case("text/x-json")
                || essence.eq_ignore_ascii_case("application/jsonrequest")
                || is_json_suffix
        }
        None => req.method() == http::Method::POST && req.uri().path() != "/user",
    };
    if alias {
        let replacement = if content_type.is_some() {
            "application/json"
        } else {
            "application/x-unstated"
        };
        req.headers_mut().insert(
            http::header::CONTENT_TYPE,
            http::HeaderValue::from_static(replacement),
        );
    }
    req
}

fn reuseport_listener(addr: SocketAddr) -> std::net::TcpListener {
    let sock = Socket::new(Domain::IPV4, Type::STREAM, Some(Protocol::TCP)).unwrap();
    sock.set_reuse_address(true).unwrap();
    sock.set_reuse_port(true).unwrap();
    sock.set_nonblocking(true).unwrap();
    sock.set_tcp_nodelay(true).unwrap();
    sock.bind(&addr.into()).unwrap();
    sock.listen(4096).unwrap();
    sock.into()
}

#[global_allocator]
static GLOBAL: snmalloc_rs::SnMalloc = snmalloc_rs::SnMalloc;

fn main() {
    let service = tower::ServiceBuilder::new()
        .map_request(media_aliases)
        .service(api::Server::new(Benchmark).into_service());
    let service = TowerToHyperService::new(service);
    static HTTP1: std::sync::LazyLock<hyper::server::conn::http1::Builder> =
        std::sync::LazyLock::new(|| {
            let mut builder = hyper::server::conn::http1::Builder::new();
            builder.pipeline_flush(true).writev(false);
            builder
        });
    let addr: SocketAddr = "0.0.0.0:3000".parse().unwrap();
    let workers = std::thread::available_parallelism()
        .map(|n| n.get())
        .unwrap_or(1);
    let threads: Vec<_> = (0..workers)
        .map(|_| {
            let service = service.clone();
            let listener = reuseport_listener(addr);
            std::thread::spawn(move || {
                let runtime = tokio::runtime::Builder::new_current_thread()
                    .enable_all()
                    .build()
                    .unwrap();
                runtime.block_on(async move {
                    let listener = tokio::net::TcpListener::from_std(listener).unwrap();
                    loop {
                        let Ok((socket, _)) = listener.accept().await else {
                            continue;
                        };
                        let service = service.clone();
                        tokio::spawn(async move {
                            let _ = HTTP1.serve_connection(TokioIo::new(socket), service).await;
                        });
                    }
                })
            })
        })
        .collect();
    // The workers serve until the process ends: on SIGTERM it ends at once, as a stopped container should.
    let signals = tokio::runtime::Builder::new_current_thread()
        .enable_io()
        .build()
        .unwrap();
    signals.block_on(async {
        let mut terminate =
            tokio::signal::unix::signal(tokio::signal::unix::SignalKind::terminate()).unwrap();
        terminate.recv().await;
    });
    drop(threads);
}
