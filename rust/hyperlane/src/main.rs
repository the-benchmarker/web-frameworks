use std::{
    cell::RefCell,
    str::from_utf8,
    time::{SystemTime, UNIX_EPOCH},
};

use hyperlane::*;

/// The canonical HTTP response Date header name.
const DATE_HEADER: &str = "Date";
/// The fixed byte length of an RFC 9110 IMF-fixdate value.
const IMF_FIXDATE_LEN: usize = 29;
/// Three-letter English weekday abbreviations indexed from Sunday.
const WEEKDAYS: [&[u8; 3]; 7] = [b"Sun", b"Mon", b"Tue", b"Wed", b"Thu", b"Fri", b"Sat"];
/// Three-letter English month abbreviations indexed from January.
const MONTHS: [&[u8; 3]; 12] = [
    b"Jan", b"Feb", b"Mar", b"Apr", b"May", b"Jun", b"Jul", b"Aug", b"Sep", b"Oct", b"Nov", b"Dec",
];

/// Thread-local cached IMF-fixdate refreshed at most once per second.
struct CachedDate {
    second: u64,
    bytes: [u8; IMF_FIXDATE_LEN],
}

thread_local! {
    static CACHED_DATE: RefCell<CachedDate> = const {
        RefCell::new(CachedDate {
            second: u64::MAX,
            bytes: *b"Thu, 01 Jan 1970 00:00:00 GMT",
        })
    };
}

/// Formats a Unix timestamp in seconds as an RFC 9110 IMF-fixdate.
///
/// # Arguments
///
/// - `u64` - Whole seconds since the Unix epoch.
/// - `&mut [u8; IMF_FIXDATE_LEN]` - Destination buffer receiving the 29-byte date.
fn format_imf_fixdate(unix_secs: u64, buf: &mut [u8; IMF_FIXDATE_LEN]) {
    let total_days: i64 = (unix_secs / 86_400) as i64;
    let sec_of_day: u32 = (unix_secs % 86_400) as u32;
    let weekday: usize = (total_days + 4).rem_euclid(7) as usize;
    let z: i64 = total_days + 719_468;
    let era: i64 = z.div_euclid(146_097);
    let doe: u64 = z.rem_euclid(146_097) as u64;
    let yoe: u64 = (doe - doe / 1_460 + doe / 36_524 - doe / 146_096) / 365;
    let y: i64 = yoe as i64 + era * 400;
    let doy: u64 = doe - (365 * yoe + yoe / 4 - yoe / 100);
    let mp: u64 = (5 * doy + 2) / 153;
    let day: u32 = (doy - (153 * mp + 2) / 5 + 1) as u32;
    let month: usize = if mp < 10 {
        (mp + 3) as usize
    } else {
        (mp - 9) as usize
    };
    let year: u32 = (y + i64::from(month <= 2)) as u32;
    let hour: u32 = sec_of_day / 3_600;
    let minute: u32 = (sec_of_day % 3_600) / 60;
    let second: u32 = sec_of_day % 60;
    buf[0..3].copy_from_slice(WEEKDAYS[weekday]);
    buf[3] = b',';
    buf[4] = b' ';
    buf[5] = b'0' + (day / 10) as u8;
    buf[6] = b'0' + (day % 10) as u8;
    buf[7] = b' ';
    buf[8..11].copy_from_slice(MONTHS[month - 1]);
    buf[11] = b' ';
    buf[12] = b'0' + ((year / 1_000) % 10) as u8;
    buf[13] = b'0' + ((year / 100) % 10) as u8;
    buf[14] = b'0' + ((year / 10) % 10) as u8;
    buf[15] = b'0' + (year % 10) as u8;
    buf[16] = b' ';
    buf[17] = b'0' + (hour / 10) as u8;
    buf[18] = b'0' + (hour % 10) as u8;
    buf[19] = b':';
    buf[20] = b'0' + (minute / 10) as u8;
    buf[21] = b'0' + (minute % 10) as u8;
    buf[22] = b':';
    buf[23] = b'0' + (second / 10) as u8;
    buf[24] = b'0' + (second % 10) as u8;
    buf[25..29].copy_from_slice(b" GMT");
}

/// Applies the cached per-second IMF-fixdate Date header to a response.
///
/// # Arguments
///
/// - `&mut Response` - The response receiving the Date header.
fn set_date_header(response: &mut Response) {
    let now_secs: u64 = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .unwrap_or_default()
        .as_secs();
    CACHED_DATE.with(|cell: &RefCell<CachedDate>| {
        let mut cache: std::cell::RefMut<'_, CachedDate> = cell.borrow_mut();
        if cache.second != now_secs {
            format_imf_fixdate(now_secs, &mut cache.bytes);
            cache.second = now_secs;
        }
        if let Ok(date) = from_utf8(&cache.bytes) {
            response.set_header(DATE_HEADER, date);
        }
    });
}

/// Builds the server configuration.
///
/// `TCP_NODELAY` is enabled: the responses are small and are written one
/// after the other, so the Nagle algorithm would delay the second write for
/// no gain.
///
/// # Returns
///
/// - `ServerConfig` - The configuration of the server.
fn init_server_config() -> ServerConfig {
    let mut server_config: ServerConfig = ServerConfig::default();
    server_config.set_address(Server::format_bind_address(DEFAULT_HOST, 3000));
    server_config.set_nodelay(Some(true));
    server_config
}

/// Builds the request configuration.
///
/// # Returns
///
/// - `RequestConfig` - The configuration of the request parser.
fn init_request_config() -> RequestConfig {
    RequestConfig::low_security()
}

/// The route that answers the index path.
#[route("/")]
struct Index;

/// Implements [`ServerHook`] for [`Index`].
impl ServerHook for Index {
    /// Builds the route.
    ///
    /// # Arguments
    ///
    /// - `&mut Stream` - The stream the request arrived on.
    /// - `&mut Context` - The context of the request.
    ///
    /// # Returns
    ///
    /// - `Self` - The route.
    async fn new(_: &mut Stream, _: &mut Context) -> Self {
        Self
    }

    /// Answers the request.
    ///
    /// The response is only filled here; the bytes leave the process in the
    /// response middleware, so every route pays for one send and not one
    /// send per handler.
    ///
    /// # Arguments
    ///
    /// - `Self` - The route.
    /// - `&mut Stream` - The stream the request arrived on.
    /// - `&mut Context` - The context of the request.
    ///
    /// # Returns
    ///
    /// - `Status` - Whether the pipeline continues.
    async fn handle(self, _: &mut Stream, ctx: &mut Context) -> Status {
        if ctx.get_request().get_method().is_get() {
            ctx.get_mut_response().set_status_code(200);
        } else {
            ctx.get_mut_response().set_status_code(404);
        }
        Status::Continue
    }
}

/// The route that answers the user path.
#[route("/user")]
struct User;

/// Implements [`ServerHook`] for [`User`].
impl ServerHook for User {
    /// Builds the route.
    ///
    /// # Arguments
    ///
    /// - `&mut Stream` - The stream the request arrived on.
    /// - `&mut Context` - The context of the request.
    ///
    /// # Returns
    ///
    /// - `Self` - The route.
    async fn new(_: &mut Stream, _: &mut Context) -> Self {
        Self
    }

    /// Answers the request.
    ///
    /// # Arguments
    ///
    /// - `Self` - The route.
    /// - `&mut Stream` - The stream the request arrived on.
    /// - `&mut Context` - The context of the request.
    ///
    /// # Returns
    ///
    /// - `Status` - Whether the pipeline continues.
    async fn handle(self, _: &mut Stream, ctx: &mut Context) -> Status {
        if ctx.get_request().get_method().is_post() {
            ctx.get_mut_response().set_status_code(200);
        } else {
            ctx.get_mut_response().set_status_code(404);
        }
        Status::Continue
    }
}

/// The route that answers the user path with a parameter.
#[route("/user/{id}")]
struct UserId;

/// Implements [`ServerHook`] for [`UserId`].
impl ServerHook for UserId {
    /// Builds the route.
    ///
    /// # Arguments
    ///
    /// - `&mut Stream` - The stream the request arrived on.
    /// - `&mut Context` - The context of the request.
    ///
    /// # Returns
    ///
    /// - `Self` - The route.
    async fn new(_: &mut Stream, _: &mut Context) -> Self {
        Self
    }

    /// Answers the request.
    ///
    /// # Arguments
    ///
    /// - `Self` - The route.
    /// - `&mut Stream` - The stream the request arrived on.
    /// - `&mut Context` - The context of the request.
    ///
    /// # Returns
    ///
    /// - `Status` - Whether the pipeline continues.
    async fn handle(self, _: &mut Stream, ctx: &mut Context) -> Status {
        if ctx.get_request().get_method().is_get() {
            let id: String = ctx.get_route_param("id");
            ctx.get_mut_response().set_status_code(200).set_body(id);
        } else {
            ctx.get_mut_response().set_status_code(404);
        }
        Status::Continue
    }
}

/// The response middleware that writes the response onto the stream.
///
/// Every route fills the response and leaves the write to this middleware, so
/// the response is built and sent exactly once per request.
#[response_middleware]
struct Send;

/// Implements [`ServerHook`] for [`Send`].
impl ServerHook for Send {
    /// Builds the middleware.
    ///
    /// # Arguments
    ///
    /// - `&mut Stream` - The stream the request arrived on.
    /// - `&mut Context` - The context of the request.
    ///
    /// # Returns
    ///
    /// - `Self` - The middleware.
    async fn new(_: &mut Stream, _: &mut Context) -> Self {
        Self
    }

    /// Writes the response onto the stream.
    ///
    /// # Arguments
    ///
    /// - `Self` - The middleware.
    /// - `&mut Stream` - The stream the request arrived on.
    /// - `&mut Context` - The context of the request.
    ///
    /// # Returns
    ///
    /// - `Status` - Whether the pipeline continues.
    async fn handle(self, stream: &mut Stream, ctx: &mut Context) -> Status {
        let response: &mut Response = ctx.get_mut_response();
        set_date_header(response);
        let data: Vec<u8> = response.build();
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
