// Web Frameworks Benchmark (v2 six-route scenario) server using Sagada + Baguio.
// Listens on 0.0.0.0:3000 with plain HTTP/1.1, no logging, and no response compression.
import std;
import os;
import json;
import baguio from "./baguio";
import sagada from "./sagada";

let HEX_DIGITS = "0123456789abcdef";

fn make_cr_set() -> ByteSet {
    var m: bool[256] = [false; 256];
    m[13] = true;
    return byte_set(m);
}
let CR_SET = make_cr_set();

// ---- ASCII & percent-decoding helpers ----

fn ascii_lower(ch: u8) -> u8 {
    return if ch >= 'A' && ch <= 'Z' { ch + 32 } else { ch };
}

fn ascii_ieq(a: const u8[:], b: const u8[:]) -> bool {
    if a.len != b.len { return false; }
    for i in a.len {
        if ascii_lower(a[i]) != ascii_lower(b[i]) { return false; }
    }
    return true;
}

fn hex_val(ch: u8) -> i64 {
    if ch >= '0' && ch <= '9' { return ch - '0'; }
    if ch >= 'a' && ch <= 'f' { return ch - 'a' + 10; }
    if ch >= 'A' && ch <= 'F' { return ch - 'A' + 10; }
    return -1;
}

fn trim_ows(s: const u8[:], lo: i64&, hi: i64&) {
    var a: i64 = 0;
    var b = s.len;
    while a < b && (s[a] == ' ' || s[a] == 9) { a += 1; }
    while b > a && (s[b - 1] == ' ' || s[b - 1] == 9) { b -= 1; }
    lo = a;
    hi = b;
}

fn is_tchar(c: u8) -> bool {
    if (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') {
        return true;
    }
    return c == '!' || c == '#' || c == '$' || c == '%' || c == '&' || c == '\''
        || c == '*' || c == '+' || c == '-' || c == '.' || c == '^' || c == '_'
        || c == '`' || c == '|' || c == '~';
}

// Strict percent-decoder into a small stack buffer; rejects invalid %XX escapes or overflow.
fn percent_decode_64(s: const u8[:], plus_as_space: bool, out: u8[..64]&) -> bool {
    out.clear();
    var i: i64 = 0;
    while i < s.len {
        if out.len >= 64 { return false; }
        let ch = s[i];
        if ch == '%' {
            if i + 2 >= s.len { return false; }
            let h1 = hex_val(s[i + 1]);
            let h2 = hex_val(s[i + 2]);
            if h1 < 0 || h2 < 0 { return false; }
            out.push(((h1 << 4) | h2) as! u8);
            i += 3;
        } else if plus_as_space && ch == '+' {
            out.push(' ');
            i += 1;
        } else {
            out.push(ch);
            i += 1;
        }
    }
    return true;
}

// ---- Media-type validators ----

// Accepts application/json, text/x-json, application/jsonrequest, and */*+json
// (case-insensitive, optional ; parameters ignored).
fn is_json_content_type(ct: const u8[:]) -> bool {
    if ct.len == 0 { return false; }
    var semi = ct.len;
    for i in ct.len {
        if ct[i] == ';' { semi = i; break; }
    }
    var lo: i64 = 0;
    var hi: i64 = 0;
    trim_ows(ct[..semi], lo, hi);
    let mt = ct[lo..hi];
    if mt.len == 0 { return false; }
    if ascii_ieq(mt, "application/json")
        || ascii_ieq(mt, "text/x-json")
        || ascii_ieq(mt, "application/jsonrequest") {
        return true;
    }
    var slash: i64 = -1;
    for i in mt.len {
        if mt[i] == '/' {
            if slash >= 0 { return false; }
            slash = i;
        } else if !is_tchar(mt[i]) {
            return false;
        }
    }
    if slash <= 0 || mt.len - slash <= 6 { return false; }
    return ascii_ieq(mt[mt.len - 5..], "+json");
}

// Validates multipart/form-data Content-Type and extracts boundary into `bnd`.
// Returns 0 on success, 415 on missing/non-multipart/form-data media type,
// 400 on missing/empty/malformed boundary.
fn parse_multipart_content_type(ct: const u8[:], bnd: u8[..80]&) -> i64 {
    bnd.clear();
    if ct.len == 0 { return 415; }
    var semi = ct.len;
    for i in ct.len {
        if ct[i] == ';' { semi = i; break; }
    }
    var lo: i64 = 0;
    var hi: i64 = 0;
    trim_ows(ct[..semi], lo, hi);
    if !ascii_ieq(ct[lo..hi], "multipart/form-data") { return 415; }

    var p = semi;
    var found = false;
    while p < ct.len {
        if ct[p] == ';' { p += 1; }
        while p < ct.len && (ct[p] == ' ' || ct[p] == 9) { p += 1; }
        if p >= ct.len { break; }
        let ks = p;
        while p < ct.len && ct[p] != '=' && ct[p] != ';' { p += 1; }
        var ke = p;
        while ke > ks && (ct[ke - 1] == ' ' || ct[ke - 1] == 9) { ke -= 1; }
        if p >= ct.len || ct[p] != '=' {
            while p < ct.len && ct[p] != ';' { p += 1; }
            continue;
        }
        p += 1;
        while p < ct.len && (ct[p] == ' ' || ct[p] == 9) { p += 1; }
        let is_bnd = ascii_ieq(ct[ks..ke], "boundary");
        if is_bnd { bnd.clear(); }
        if p < ct.len && ct[p] == '"' {
            p += 1;
            var closed = false;
            while p < ct.len {
                let ch = ct[p];
                p += 1;
                if ch == '"' { closed = true; break; }
                var out_ch = ch;
                if ch == '\\' {
                    if p >= ct.len { return 400; }
                    out_ch = ct[p];
                    p += 1;
                }
                if is_bnd {
                    if bnd.len >= 70 || out_ch == 0 || out_ch == 10 || out_ch == 13 { return 400; }
                    bnd.push(out_ch);
                }
            }
            if !closed { return 400; }
            while p < ct.len && ct[p] != ';' { p += 1; }
        } else {
            let vs = p;
            while p < ct.len && ct[p] != ';' { p += 1; }
            var ve = p;
            while ve > vs && (ct[ve - 1] == ' ' || ct[ve - 1] == 9) { ve -= 1; }
            if is_bnd {
                let vlen = ve - vs;
                if vlen > 70 { return 400; }
                for k in vs..ve {
                    let ch = ct[k];
                    if ch == 0 || ch == 10 || ch == 13 || ch == '"' { return 400; }
                    bnd.push(ch);
                }
            }
        }
        if is_bnd { found = true; }
    }
    if !found || bnd.len == 0 { return 400; }
    return 0;
}

// ---- Multipart body parser (RFC 2046) ----

fn parse_content_disposition(val: const u8[:], is_file_field: bool&,
                             has_filename: bool&, filename_nonempty: bool&) -> bool {
    is_file_field = false;
    has_filename = false;
    filename_nonempty = false;
    var semi = val.len;
    for i in val.len {
        if val[i] == ';' { semi = i; break; }
    }
    var lo: i64 = 0;
    var hi: i64 = 0;
    trim_ows(val[..semi], lo, hi);
    if !ascii_ieq(val[lo..hi], "form-data") { return false; }

    var p = semi;
    while p < val.len {
        if val[p] == ';' { p += 1; }
        while p < val.len && (val[p] == ' ' || val[p] == 9) { p += 1; }
        if p >= val.len { break; }
        let ks = p;
        while p < val.len && val[p] != '=' && val[p] != ';' { p += 1; }
        var ke = p;
        while ke > ks && (val[ke - 1] == ' ' || val[ke - 1] == 9) { ke -= 1; }
        if p >= val.len || val[p] != '=' {
            while p < val.len && val[p] != ';' { p += 1; }
            continue;
        }
        p += 1;
        while p < val.len && (val[p] == ' ' || val[p] == 9) { p += 1; }
        let is_nm = ascii_ieq(val[ks..ke], "name");
        let is_fn = ascii_ieq(val[ks..ke], "filename");
        var vbuf: u8[..64] = [];
        var vlen: i64 = 0;
        if p < val.len && val[p] == '"' {
            p += 1;
            var closed = false;
            while p < val.len {
                let ch = val[p];
                p += 1;
                if ch == '"' { closed = true; break; }
                var out_ch = ch;
                if ch == '\\' {
                    if p >= val.len { return false; }
                    out_ch = val[p];
                    p += 1;
                }
                vlen += 1;
                if vbuf.len < 64 { vbuf.push(out_ch); }
            }
            if !closed { return false; }
            while p < val.len && val[p] != ';' { p += 1; }
        } else {
            let vs = p;
            while p < val.len && val[p] != ';' { p += 1; }
            var ve = p;
            while ve > vs && (val[ve - 1] == ' ' || val[ve - 1] == 9) { ve -= 1; }
            vlen = ve - vs;
            for k in vs..ve {
                if vbuf.len < 64 { vbuf.push(val[k]); }
            }
        }
        if is_nm {
            is_file_field = vlen == 4 && vbuf[..] == "file";
        } else if is_fn {
            has_filename = true;
            filename_nonempty = vlen > 0;
        }
    }
    return true;
}

// Finds next "\r\n--<bnd>" followed by "\r\n" or "--" starting at `from`.
fn find_boundary_delim(body: const u8[:], from: i64, bnd: const u8[:]) -> i64 {
    let bl = bnd.len;
    let need = 4 + bl + 2;
    if from < 0 || body.len - from < need { return -1; }
    let lim = body.len - need;
    var i = from;
    while i <= lim {
        let hit = find_any(body[i..lim + 1], CR_SET);
        if hit < 0 { return -1; }
        i += hit;
        if body[i + 1] == 10 && body[i + 2] == '-' && body[i + 3] == '-' {
            if body[i + 4..i + 4 + bl] == bnd {
                let a = body[i + 4 + bl];
                let b = body[i + 5 + bl];
                if (a == 13 && b == 10) || (a == '-' && b == '-') { return i; }
            }
        }
        i += 1;
    }
    return -1;
}

fn parse_multipart_upload(body: const u8[:], bnd: const u8[:],
                          file_start_out: i64&, file_end_out: i64&) -> bool {
    file_start_out = 0;
    file_end_out = 0;
    let bl = bnd.len;
    if bl == 0 || body.len < 2 + bl + 2 { return false; }
    if body[0] != '-' || body[1] != '-' || body[2..2 + bl] != bnd { return false; }
    var p = 2 + bl;
    if body[p] == '-' && body[p + 1] == '-' { return false; }
    if body[p] != 13 || body[p + 1] != 10 { return false; }
    p += 2;

    var file_count: i64 = 0;
    var file_start: i64 = 0;
    var file_end: i64 = 0;
    var closed = false;

    loop {
        var has_disp = false;
        var is_file_field = false;
        var has_filename = false;
        var filename_nonempty = false;
        loop {
            var nl: i64 = -1;
            var q = p;
            while q + 1 < body.len {
                if body[q] == 13 && body[q + 1] == 10 { nl = q; break; }
                q += 1;
            }
            if nl < 0 { return false; }
            if nl == p { p = nl + 2; break; }
            let line = body[p..nl];
            var colon: i64 = -1;
            for k in line.len {
                if line[k] == ':' { colon = k; break; }
            }
            if colon <= 0 { return false; }
            if ascii_ieq(line[..colon], "content-disposition") {
                has_disp = true;
                var vlo: i64 = 0;
                var vhi: i64 = 0;
                trim_ows(line[colon + 1..], vlo, vhi);
                if !parse_content_disposition(
                    line[colon + 1 + vlo..colon + 1 + vhi],
                    is_file_field, has_filename, filename_nonempty
                ) {
                    return false;
                }
            }
            p = nl + 2;
        }
        let bstart = p;
        let bend = find_boundary_delim(body, bstart, bnd);
        if bend < 0 { return false; }

        if has_disp && is_file_field {
            if !has_filename {
                // Non-file text field named "file" is invalid even alongside a real upload.
                return false;
            }
            if filename_nonempty {
                file_count += 1;
                if file_count > 1 { return false; }
                file_start = bstart;
                file_end = bend;
            }
        }

        let after = bend + 4 + bl;
        if body[after] == '-' && body[after + 1] == '-' {
            closed = true;
            break;
        }
        p = after + 2;
    }

    if !closed || file_count != 1 { return false; }
    file_start_out = file_start;
    file_end_out = file_end;
    return true;
}

// ---- Route definitions & handlers ----

enum Bench {
    Root,
    GetUser,
    PostUser,
    Serialization,
    Deserialization,
    Upload,
}

fn sagada::handle(r: Bench.Root, ctx: sagada::Context) -> sagada::Response {
    let _ = r;
    let _ = ctx;
    return sagada::status(sagada::STATUS_OK);
}

fn sagada::handle(r: Bench.PostUser, ctx: sagada::Context) -> sagada::Response {
    let _ = r;
    let _ = ctx;
    return sagada::status(sagada::STATUS_OK);
}

fn sagada::handle(r: Bench.GetUser, ctx: sagada::Context) -> sagada::Response {
    let _ = r;
    let raw, ok = sagada::path_param(ctx, "id");
    if !ok { return sagada::status(sagada::STATUS_BAD_REQUEST); }
    var id: u8[..64] = [];
    if !percent_decode_64(raw[..], false, id) {
        return sagada::status(sagada::STATUS_BAD_REQUEST);
    }
    if id.len != 8 { return sagada::status(sagada::STATUS_BAD_REQUEST); }
    for i in 8 {
        let ch = id[i];
        if ch < '0' || ch > '9' {
            return sagada::status(sagada::STATUS_BAD_REQUEST);
        }
    }
    var out: u8[>..] = [];
    out.push('{');
    json::format_key(out, "id");
    json::format_string(out, id[..]);
    out.push('}');
    return sagada::json_raw(sagada::STATUS_OK, out[..]);
}

fn sagada::handle(r: Bench.Serialization, ctx: sagada::Context) -> sagada::Response {
    let _ = r;
    let rq = sagada::raw_query(ctx);
    if rq.len == 0 { return sagada::status(sagada::STATUS_BAD_REQUEST); }
    var eq: i64 = -1;
    for i in rq.len {
        let ch = rq[i];
        if ch == '&' { return sagada::status(sagada::STATUS_BAD_REQUEST); }
        if ch == '=' && eq < 0 { eq = i; }
    }
    if eq <= 0 || eq + 1 >= rq.len {
        return sagada::status(sagada::STATUS_BAD_REQUEST);
    }
    var key: u8[..64] = [];
    var seed: u8[..64] = [];
    if !percent_decode_64(rq[..eq], true, key) || key[..] != "seed" {
        return sagada::status(sagada::STATUS_BAD_REQUEST);
    }
    if !percent_decode_64(rq[eq + 1..], true, seed) || seed.len != 8 {
        return sagada::status(sagada::STATUS_BAD_REQUEST);
    }
    for i in 8 {
        let ch = seed[i];
        if ch < 'a' || ch > 'z' {
            return sagada::status(sagada::STATUS_BAD_REQUEST);
        }
    }
    var out: u8[>..] = [];
    out.push('[');
    for i in 100 {
        if i > 0 { out.push(','); }
        out.push('{');
        json::format_key(out, "seed");
        json::format_string(out, seed[..]);
        out.push('}');
    }
    out.push(']');
    return sagada::json_raw(sagada::STATUS_OK, out[..]);
}

fn sagada::handle(r: Bench.Deserialization, ctx: sagada::Context) -> sagada::Response {
    let _ = r;
    // Check Content-Type before query or body parsing so unsupported media types always return 415.
    let ct, has_ct = sagada::content_type(ctx);
    if !has_ct || !is_json_content_type(ct[..]) {
        return sagada::status(sagada::STATUS_UNSUPPORTED_MEDIA_TYPE);
    }
    let u = sagada::uri(ctx);
    for i in u.len {
        if u[i] == '?' { return sagada::status(sagada::STATUS_BAD_REQUEST); }
    }
    let body = sagada::body_bytes(ctx);
    if body.len == 0 { return sagada::status(sagada::STATUS_BAD_REQUEST); }

    var jr = json::reader(body[..]);
    if json::peek(jr) != '{' {
        return sagada::status(sagada::STATUS_BAD_REQUEST);
    }
    var seen_items = false;
    var ok = true;
    var cnt: i64 = 0;
    var sum: i64 = 0;
    json::each_member(jr) { key =>
        if key == "items" {
            if seen_items || json::peek(jr) != '[' {
                ok = false;
                json::skip(jr);
            } else {
                seen_items = true;
                json::each_element(jr) {
                    if json::peek(jr) != '{' {
                        ok = false;
                        json::skip(jr);
                    } else {
                        var got_id = false;
                        var item_id: i64 = 0;
                        json::each_member(jr) { ik =>
                            if ik == "id" {
                                let v = json::read_number(jr);
                                if jr.error.len == 0 {
                                    if v >= 0.0 && v <= 1000000.0 {
                                        let iv = v as! i64;
                                        if (iv as f64) == v {
                                            item_id = iv;
                                            got_id = true;
                                        } else {
                                            ok = false;
                                        }
                                    } else {
                                        ok = false;
                                    }
                                }
                            } else {
                                json::skip(jr);
                            }
                        };
                        if !got_id { ok = false; }
                        cnt += 1;
                        sum += item_id;
                    }
                };
            }
        } else {
            json::skip(jr);
        }
    };
    if !json::finish(jr) || !ok || !seen_items || cnt != 100 {
        return sagada::status(sagada::STATUS_BAD_REQUEST);
    }

    var out: u8[>..] = [];
    out.push('{');
    json::format_key(out, "count");
    json::format_int(out, cnt);
    out.push(',');
    json::format_key(out, "checksum");
    json::format_int(out, sum);
    out.push('}');
    return sagada::json_raw(sagada::STATUS_OK, out[..]);
}

fn sagada::handle(r: Bench.Upload, ctx: sagada::Context) -> sagada::Response {
    let _ = r;
    // Validate media type (415) and boundary (400) before reading or parsing the body.
    let ct, has_ct = sagada::content_type(ctx);
    if !has_ct { return sagada::status(sagada::STATUS_UNSUPPORTED_MEDIA_TYPE); }
    var bnd: u8[..80] = [];
    let crc = parse_multipart_content_type(ct[..], bnd);
    if crc != 0 { return sagada::status(crc); }

    let body = sagada::body_bytes(ctx);
    var fstart: i64 = 0;
    var fend: i64 = 0;
    if !parse_multipart_upload(body[..], bnd[..], fstart, fend) {
        return sagada::status(sagada::STATUS_BAD_REQUEST);
    }

    let file_slice = body[fstart..fend];
    let digest = sagada::sha256(file_slice);
    if digest.len != 32 {
        return sagada::status(sagada::STATUS_INTERNAL_SERVER_ERROR);
    }
    var hex: u8[64] = [0; 64];
    for i in 32 {
        let b = digest[i];
        hex[i * 2] = HEX_DIGITS[(b >> 4) as i64];
        hex[i * 2 + 1] = HEX_DIGITS[(b & 15) as i64];
    }

    var out: u8[>..] = [];
    out.push('{');
    json::format_key(out, "first_byte");
    if file_slice.len > 0 {
        json::format_int(out, file_slice[0]);
    } else {
        out.append("null");
    }
    out.push(',');
    json::format_key(out, "last_byte");
    if file_slice.len > 0 {
        json::format_int(out, file_slice[file_slice.len - 1]);
    } else {
        out.append("null");
    }
    out.push(',');
    json::format_key(out, "checksum");
    json::format_string(out, hex[..]);
    out.push('}');
    return sagada::json_raw(sagada::STATUS_OK, out[..]);
}

thread_fn bench_worker(rt: baguio::CoroRuntime, wid: i64) {
    sagada::run_routes<Bench>(rt, wid);
}

// Parse Linux /proc/self/status `Cpus_allowed_list:` so container --cpuset-cpus limits are respected.
fn parse_cpuset_list(s: const u8[:]) -> i64 {
    var total: i64 = 0;
    var i: i64 = 0;
    while i < s.len {
        while i < s.len && (s[i] == ' ' || s[i] == 9 || s[i] == ',') { i += 1; }
        if i >= s.len || s[i] == 10 || s[i] == 13 { break; }
        if s[i] < '0' || s[i] > '9' { return 0; }
        var a: i64 = 0;
        while i < s.len && s[i] >= '0' && s[i] <= '9' {
            a = a * 10 + (s[i] - '0');
            i += 1;
        }
        if i < s.len && s[i] == '-' {
            i += 1;
            if i >= s.len || s[i] < '0' || s[i] > '9' { return 0; }
            var b: i64 = 0;
            while i < s.len && s[i] >= '0' && s[i] <= '9' {
                b = b * 10 + (s[i] - '0');
                i += 1;
            }
            if b < a { return 0; }
            total += (b - a) + 1;
        } else {
            total += 1;
        }
    }
    return total;
}

fn detect_workers() -> i64 {
    var buf: u8[>..] = [];
    if read_file("/proc/self/status", buf) {
        let key = "Cpus_allowed_list:";
        var pos: i64 = 0;
        while pos < buf.len {
            var nl = pos;
            while nl < buf.len && buf[nl] != 10 { nl += 1; }
            let line = buf[pos..nl];
            if line.len > key.len && line[..key.len] == key {
                let n = parse_cpuset_list(line[key.len..]);
                if n > 0 {
                    return if n > 64 { 64 } else { n };
                }
            }
            pos = nl + 1;
        }
    }
    return 4;
}

fn main() {
    let app = sagada::router_new();
    let _ = sagada::get<Bench>(app, "/", "Root");
    let _ = sagada::get<Bench>(app, "/user/{id}", "GetUser");
    let _ = sagada::post<Bench>(app, "/user", "PostUser");
    let _ = sagada::get<Bench>(app, "/serialization", "Serialization");
    let _ = sagada::post<Bench>(app, "/deserialization", "Deserialization");
    let _ = sagada::post<Bench>(app, "/upload", "Upload");

    var cfg = sagada::server_config_default();
    cfg.workers = detect_workers();
    cfg.max_body_bytes = 4 * 1024 * 1024;

    let srv, tids = sagada::start(app, sagada::bind_tcp("0.0.0.0", 3000), cfg, bench_worker);
    let sig_int = baguio::signal_ctrl_c(srv.crt);
    let sig_term = baguio::signal_unix(srv.crt, baguio::SIG_TERM);
    loop {
        if baguio::signal_try_recv(sig_int) > 0 || baguio::signal_try_recv(sig_term) > 0 {
            break;
        }
        baguio::sleep_blocking_ms(25);
    }
    baguio::close(sig_int);
    baguio::close(sig_term);
    sagada::stop_server(srv, tids[..]);
    sagada::router_destroy(app);
}
