// Web Frameworks Benchmark (v2 six-route scenario) handler module for naati.
// Uses Goose's stdlib `json` module for JSON parsing & serialization and OpenSSL EVP_sha256 for upload hashing.
// Routes on port 3000:
//   GET  /                              -> 200 "" (handled by naati's native return fast path in naati.conf)
//   GET  /user/{id}                     -> 200 {"id":"<8 ASCII digits>"} (400 on invalid id)
//   POST /user                          -> 200 ""
//   GET  /serialization?seed=<8 a-z>    -> 200 [{"seed":"..."} x 100] (400 on invalid/extra/duplicate query)
//   POST /deserialization               -> 200 {"count":100,"checksum":N} (415 bad Content-Type, 400 bad query/JSON/schema)
//   POST /upload                        -> 200 {"first_byte":B|null,"last_byte":B|null,"checksum":"<sha256>"} (415/400)
import std;
import json;
import core.sys;
import http.hsys;
import http.hreq;
import http.hstate;
import http.hout;
import http.hmods;
import http.hconn;
import http.haccess;
import upstream.uengine;
import conf.http_conf;

let WB_HEX = "0123456789abcdef";

fn wb_make_cr_bs() -> ByteSet {
    var m: bool[256] = [false; 256];
    m[13] = true;
    return byte_set(m);
}
let wb_cr_bs = wb_make_cr_bs();

// Grow-only body staging buffer (safe for json::reader slices under Goose §5.2).
var wb_body_buf: u8[>..] = [];
var wb_body_len: i64 = 0;
var wb_bnd_buf: u8[..80] = [];
var wb_dec_key: u8[..64] = [];
var wb_dec_val: u8[..64] = [];

fn wb_body_reset() { wb_body_len = 0; }
fn wb_body_append(s: const u8[:]) {
    if s.len == 0 { return; }
    let need = wb_body_len + s.len;
    if wb_body_buf.len < need { wb_body_buf.resize(need, 0); }
    wb_body_buf[wb_body_len..need].move_from(s);
    wb_body_len = need;
}

// ---- response helpers ----

fn wb_send_empty(r: Req&, status: i64) -> i64 {
    r.o_status = status;
    r.o_clen = 0;
    r.o_ctype = rq_add(r, "text/plain");
    var done = false;
    let rc = hm_send_header(r, done);
    if done { return rc; }
    return RC_OK;
}

fn wb_send_json(r: Req&, body: const u8[:]) -> i64 {
    if r.method == M_HEAD { r.header_only = true; }
    r.o_status = 200;
    r.o_clen = body.len;
    r.o_ctype = rq_add(r, "application/json");
    var done = false;
    let rc = hm_send_header(r, done);
    if done { return rc; }
    if !r.header_only && body.len > 0 { ho_buf.append(body); }
    return RC_OK;
}

// ---- ASCII & percent-decoding helpers ----

fn wb_lower(ch: u8) -> u8 {
    return if ch >= 'A' && ch <= 'Z' { ch + 32 } else { ch };
}

fn wb_ieq(a: const u8[:], b: const u8[:]) -> bool {
    if a.len != b.len { return false; }
    for i in a.len {
        if wb_lower(a[i]) != wb_lower(b[i]) { return false; }
    }
    return true;
}

fn wb_hex_val(ch: u8) -> i64 {
    if ch >= '0' && ch <= '9' { return ch - '0'; }
    if ch >= 'a' && ch <= 'f' { return ch - 'a' + 10; }
    if ch >= 'A' && ch <= 'F' { return ch - 'A' + 10; }
    return -1;
}

fn wb_trim_range(s: const u8[:], lo: i64&, hi: i64&) {
    var a: i64 = 0;
    var b = s.len;
    while a < b && (s[a] == ' ' || s[a] == 9) { a++; }
    while b > a && (s[b - 1] == ' ' || s[b - 1] == 9) { b--; }
    lo = a;
    hi = b;
}

// Decodes a query component into out (max 64 bytes); '+' decodes to ' '. Returns false on invalid % escape or overflow.
fn wb_decode_query_part(s: const u8[:], out: u8[..64]&) -> bool {
    out.clear();
    var i: i64 = 0;
    while i < s.len {
        if out.len >= 64 { return false; }
        let ch = s[i];
        if ch == '%' {
            if i + 2 >= s.len { return false; }
            let h1 = wb_hex_val(s[i + 1]);
            let h2 = wb_hex_val(s[i + 2]);
            if h1 < 0 || h2 < 0 { return false; }
            out.push(((h1 << 4) | h2) as! u8);
            i += 3;
        } else if ch == '+' {
            out.push(' ');
            i++;
        } else {
            out.push(ch);
            i++;
        }
    }
    return true;
}

// ---- media type helpers ----

// Accepts application/json, text/x-json, application/jsonrequest, and */*+json (case-insensitive, parameters ignored).
fn wb_is_json_ctype(ct: const u8[:]) -> bool {
    if ct.len == 0 { return false; }
    var semi = ct.len;
    for i in ct.len { if ct[i] == ';' { semi = i; break; } }
    var lo: i64 = 0;
    var hi: i64 = 0;
    wb_trim_range(ct[..semi], lo, hi);
    let mt = ct[lo..hi];
    if mt.len == 0 { return false; }
    if wb_ieq(mt, "application/json") || wb_ieq(mt, "text/x-json") || wb_ieq(mt, "application/jsonrequest") {
        return true;
    }
    // Structured syntax suffix: <type>/<subtype>+json (non-empty type and subtype, single '/')
    var slash: i64 = -1;
    for i in mt.len {
        if mt[i] == '/' {
            if slash >= 0 { return false; }
            slash = i;
        }
    }
    if slash <= 0 || mt.len - slash <= 6 { return false; }
    return wb_ieq(mt[mt.len - 5..], "+json");
}

// Checks multipart/form-data media type and extracts boundary into wb_bnd_buf.
// Returns 0 on success, 415 on missing/non-multipart/form-data media type, 400 on missing/empty/invalid boundary.
fn wb_parse_multipart_ctype(ct: const u8[:], bnd: u8[..80]&) -> i64 {
    bnd.clear();
    if ct.len == 0 { return 415; }
    var semi = ct.len;
    for i in ct.len { if ct[i] == ';' { semi = i; break; } }
    var lo: i64 = 0;
    var hi: i64 = 0;
    wb_trim_range(ct[..semi], lo, hi);
    if !wb_ieq(ct[lo..hi], "multipart/form-data") { return 415; }
    // Parse semicolon-separated parameters for boundary=...
    var p = semi;
    var found = false;
    while p < ct.len {
        if ct[p] == ';' { p++; }
        while p < ct.len && (ct[p] == ' ' || ct[p] == 9) { p++; }
        if p >= ct.len { break; }
        let ks = p;
        while p < ct.len && ct[p] != '=' && ct[p] != ';' { p++; }
        var ke = p;
        while ke > ks && (ct[ke - 1] == ' ' || ct[ke - 1] == 9) { ke--; }
        if p >= ct.len || ct[p] != '=' {
            while p < ct.len && ct[p] != ';' { p++; }
            continue;
        }
        p++; // skip '='
        while p < ct.len && (ct[p] == ' ' || ct[p] == 9) { p++; }
        let is_bnd = wb_ieq(ct[ks..ke], "boundary");
        if is_bnd { bnd.clear(); }
        if p < ct.len && ct[p] == '"' {
            p++;
            var closed = false;
            while p < ct.len {
                let ch = ct[p];
                p++;
                if ch == '"' { closed = true; break; }
                var out_ch = ch;
                if ch == '\\' {
                    if p >= ct.len { return 400; }
                    out_ch = ct[p];
                    p++;
                }
                if is_bnd {
                    if bnd.len >= 70 || out_ch == 0 || out_ch == 10 || out_ch == 13 { return 400; }
                    bnd.push(out_ch);
                }
            }
            if !closed { return 400; }
            while p < ct.len && ct[p] != ';' { p++; }
        } else {
            let vs = p;
            while p < ct.len && ct[p] != ';' { p++; }
            var ve = p;
            while ve > vs && (ct[ve - 1] == ' ' || ct[ve - 1] == 9) { ve--; }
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

// ---- Route 4: GET /serialization?seed=<8 lowercase ASCII letters> ----

fn wb_handle_serialization(r: Req&) -> i64 {
    let drc = hn_discard_body(r);
    if drc != 0 { return drc; }
    if !r.has_args { return wb_send_empty(r, 400); }
    let args = rq_s(r, r.args);
    if args.len == 0 { return wb_send_empty(r, 400); }
    // Any '&' means multiple or extra query parameters; reject immediately before collapsing.
    var eq: i64 = -1;
    for i in args.len {
        let ch = args[i];
        if ch == '&' { return wb_send_empty(r, 400); }
        if ch == '=' && eq < 0 { eq = i; }
    }
    if eq <= 0 || eq + 1 >= args.len { return wb_send_empty(r, 400); }
    if !wb_decode_query_part(args[..eq], wb_dec_key) { return wb_send_empty(r, 400); }
    if wb_dec_key[..] != "seed" { return wb_send_empty(r, 400); }
    if !wb_decode_query_part(args[eq + 1..], wb_dec_val) { return wb_send_empty(r, 400); }
    if wb_dec_val.len != 8 { return wb_send_empty(r, 400); }
    for ch in wb_dec_val {
        if ch < 'a' || ch > 'z' { return wb_send_empty(r, 400); }
    }
    var out: u8[>..] = [];
    out.push('[');
    for i in 100 {
        if i > 0 { out.push(','); }
        out.push('{');
        json::format_key(out, "seed");
        json::format_string(out, wb_dec_val[..]);
        out.push('}');
    }
    out.push(']');
    return wb_send_json(r, out[..]);
}

// ---- Route 5: POST /deserialization ----

// Parses JSON body and computes count (must be 100) and checksum (sum of integral IDs in [0, 1000000]).
// Does zero hn_mem / request mutations so caller can pass hn_mem slices directly without copying.
fn wb_parse_deser(body: const u8[:], count_out: i64&, sum_out: i64&) -> bool {
    count_out = 0;
    sum_out = 0;
    if body.len == 0 { return false; }
    var jr = json::reader(body);
    if json::peek(jr) != '{' { return false; }
    var seen_items = false;
    var ok = true;
    var cnt: i64 = 0;
    var sum: i64 = 0;
    json::each_member(jr) { key =>
        if key == "items" {
            if seen_items { ok = false; json::skip(jr); }
            else if json::peek(jr) != '[' { ok = false; json::skip(jr); }
            else {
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
                        cnt++;
                        sum += item_id;
                    }
                };
            }
        } else {
            json::skip(jr);
        }
    };
    if !json::finish(jr) || !ok || !seen_items || cnt != 100 { return false; }
    count_out = cnt;
    sum_out = sum;
    return true;
}

fn wb_send_deser(r: Req&, count: i64, checksum: i64) -> i64 {
    var out: u8[>..] = [];
    out.push('{');
    json::format_key(out, "count");
    json::format_int(out, count);
    out.push(',');
    json::format_key(out, "checksum");
    json::format_int(out, checksum);
    out.push('}');
    return wb_send_json(r, out[..]);
}

// ---- Route 6: POST /upload ----

// Parses Content-Disposition header value for form-data name and filename parameters.
fn wb_parse_disposition(val: const u8[:], is_file_field: bool&, has_filename: bool&, filename_nonempty: bool&) -> bool {
    is_file_field = false;
    has_filename = false;
    filename_nonempty = false;
    var semi = val.len;
    for i in val.len { if val[i] == ';' { semi = i; break; } }
    var lo: i64 = 0;
    var hi: i64 = 0;
    wb_trim_range(val[..semi], lo, hi);
    if !wb_ieq(val[lo..hi], "form-data") { return false; }
    var p = semi;
    while p < val.len {
        if val[p] == ';' { p++; }
        while p < val.len && (val[p] == ' ' || val[p] == 9) { p++; }
        if p >= val.len { break; }
        let ks = p;
        while p < val.len && val[p] != '=' && val[p] != ';' { p++; }
        var ke = p;
        while ke > ks && (val[ke - 1] == ' ' || val[ke - 1] == 9) { ke--; }
        if p >= val.len || val[p] != '=' {
            while p < val.len && val[p] != ';' { p++; }
            continue;
        }
        p++; // skip '='
        while p < val.len && (val[p] == ' ' || val[p] == 9) { p++; }
        let is_nm = wb_ieq(val[ks..ke], "name");
        let is_fn = wb_ieq(val[ks..ke], "filename");
        var vbuf: u8[..64] = [];
        var vlen: i64 = 0;
        if p < val.len && val[p] == '"' {
            p++;
            var closed = false;
            while p < val.len {
                let ch = val[p];
                p++;
                if ch == '"' { closed = true; break; }
                var out_ch = ch;
                if ch == '\\' {
                    if p >= val.len { return false; }
                    out_ch = val[p];
                    p++;
                }
                vlen++;
                if vbuf.len < 64 { vbuf.push(out_ch); }
            }
            if !closed { return false; }
            while p < val.len && val[p] != ';' { p++; }
        } else {
            let vs = p;
            while p < val.len && val[p] != ';' { p++; }
            var ve = p;
            while ve > vs && (val[ve - 1] == ' ' || val[ve - 1] == 9) { ve--; }
            vlen = ve - vs;
            for k in vs..ve { if vbuf.len < 64 { vbuf.push(val[k]); } }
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

// Finds next multipart boundary "\r\n--<bnd>" followed by "\r\n" or "--" starting at from.
// Returns index of '\r' or -1 if not found.
fn wb_find_boundary(body: const u8[:], from: i64, bnd: const u8[:]) -> i64 {
    let bl = bnd.len;
    let need = 4 + bl + 2; // "\r\n--" + bnd + ("\r\n" | "--")
    if from < 0 || body.len - from < need { return -1; }
    let lim = body.len - need;
    var i = from;
    while i <= lim {
        let hit = find_any(body[i..lim + 1], wb_cr_bs);
        if hit < 0 { return -1; }
        i += hit;
        if body[i + 1] == 10 && body[i + 2] == '-' && body[i + 3] == '-' {
            if body[i + 4..i + 4 + bl] == bnd {
                let a = body[i + 4 + bl];
                let b = body[i + 5 + bl];
                if (a == 13 && b == 10) || (a == '-' && b == '-') { return i; }
            }
        }
        i++;
    }
    return -1;
}

// Parses multipart/form-data body, validates exactly one uploaded `file` part, and computes byte samples & SHA-256 hex.
// Does zero hn_mem / request mutations so caller can pass hn_mem slices directly without copying.
fn wb_parse_upload(body: const u8[:], bnd: const u8[:],
                   has_bytes_out: bool&, fb_out: i64&, lb_out: i64&, hex_out: u8[64]&) -> bool {
    has_bytes_out = false;
    fb_out = 0;
    lb_out = 0;
    let bl = bnd.len;
    if bl == 0 || body.len < 2 + bl + 2 { return false; }
    if body[0] != '-' || body[1] != '-' || body[2..2 + bl] != bnd { return false; }
    var p = 2 + bl;
    // Empty multipart "--boundary--" has 0 parts -> no file -> 400.
    if body[p] == '-' && body[p + 1] == '-' { return false; }
    if body[p] != 13 || body[p + 1] != 10 { return false; }
    p += 2;

    var file_count: i64 = 0;
    var file_start: i64 = 0;
    var file_end: i64 = 0;
    var closed = false;

    loop {
        // Parse part headers line by line until empty CRLF line.
        var has_disp = false;
        var is_file_field = false;
        var has_filename = false;
        var filename_nonempty = false;
        loop {
            var nl: i64 = -1;
            var q = p;
            while q + 1 < body.len {
                if body[q] == 13 && body[q + 1] == 10 { nl = q; break; }
                q++;
            }
            if nl < 0 { return false; }
            if nl == p { p = nl + 2; break; }
            let line = body[p..nl];
            var colon: i64 = -1;
            for k in line.len { if line[k] == ':' { colon = k; break; } }
            if colon <= 0 { return false; }
            if wb_ieq(line[..colon], "content-disposition") {
                has_disp = true;
                var vlo: i64 = 0;
                var vhi: i64 = 0;
                wb_trim_range(line[colon + 1..], vlo, vhi);
                if !wb_parse_disposition(line[colon + 1 + vlo..colon + 1 + vhi], is_file_field, has_filename, filename_nonempty) {
                    return false;
                }
            }
            p = nl + 2;
        }
        let bstart = p;
        let bend = wb_find_boundary(body, bstart, bnd);
        if bend < 0 { return false; }

        if has_disp && is_file_field {
            if !has_filename {
                // Non-file text field named "file" is invalid (including alongside a real file part).
                return false;
            }
            if filename_nonempty {
                file_count++;
                if file_count > 1 { return false; }
                file_start = bstart;
                file_end = bend;
            }
            // filename="" (unselected file input) is ignored.
        }

        let after = bend + 4 + bl;
        if body[after] == '-' && body[after + 1] == '-' {
            closed = true;
            break;
        }
        // body[after..after+2] == "\r\n"
        p = after + 2;
    }

    if !closed || file_count != 1 { return false; }
    let file_slice = body[file_start..file_end];
    if file_slice.len > 0 {
        has_bytes_out = true;
        fb_out = file_slice[0];
        lb_out = file_slice[file_slice.len - 1];
    }
    var md: u8[32] = [0; 32];
    let n = hio_digest(2, file_slice, md[..]);
    if n != 32 { return false; }
    for i in 32 {
        let b = md[i];
        hex_out[i * 2] = WB_HEX[(b >> 4) as i64];
        hex_out[i * 2 + 1] = WB_HEX[(b & 15) as i64];
    }
    return true;
}

fn wb_send_upload(r: Req&, has_bytes: bool, fb: i64, lb: i64, hex: const u8[:]) -> i64 {
    var out: u8[>..] = [];
    out.push('{');
    json::format_key(out, "first_byte");
    if has_bytes { json::format_int(out, fb); } else { out.append("null"); }
    out.push(',');
    json::format_key(out, "last_byte");
    if has_bytes { json::format_int(out, lb); } else { out.append("null"); }
    out.push(',');
    json::format_key(out, "checksum");
    json::format_string(out, hex);
    out.push('}');
    return wb_send_json(r, out[..]);
}

// ---- fast inline HTTP/1.1 body reader for already-buffered requests ----
// Returns 1 if entire Content-Length body is in hn_mem[off_out..off_out+len_out] (zero-copy),
// 2 if entire chunked body was decoded into wb_body_buf, or 0 to fall back to UM_WBENCH.
fn wb_try_inline_body(r: Req&, off_out: i64&, len_out: i64&) -> i64 {
    off_out = 0;
    len_out = 0;
    var c .= hn_conns.items[r.conn];
    if c.h2s >= 0 || c.h3s >= 0 || r.sr >= 0 || r.h_expect.off >= 0 { return 0; }
    if !r.chunked {
        if r.content_length_n < 0 { return 0; }
        if c.cl_left != r.content_length_n { return 0; }
        let have = c.ib_len - c.in_pos;
        if have < c.cl_left { return 0; }
        off_out = c.ib_off + c.in_pos;
        len_out = c.cl_left;
        c.in_pos += c.cl_left;
        c.cl_left = 0;
        r.lingering_close = false;
        return 1;
    }
    var pos = c.in_pos;
    let lim = c.ib_len;
    wb_body_reset();
    loop {
        if pos >= lim { return 0; }
        var sz: i64 = 0;
        var digits = 0;
        while pos < lim {
            let d = hn_hex(hn_mem.items[c.ib_off + pos]);
            if d < 0 { break; }
            sz = sz * 16 + d;
            digits++;
            pos++;
            if sz > 524288 || digits > 8 { return 0; }
        }
        if digits == 0 || pos + 1 >= lim { return 0; }
        if hn_mem.items[c.ib_off + pos] != 13 || hn_mem.items[c.ib_off + pos + 1] != 10 { return 0; }
        pos += 2;
        if sz == 0 {
            if pos + 1 >= lim { return 0; }
            if hn_mem.items[c.ib_off + pos] != 13 || hn_mem.items[c.ib_off + pos + 1] != 10 { return 0; }
            pos += 2;
            c.in_pos = pos;
            r.ck_state = 100;
            r.lingering_close = false;
            return 2;
        }
        if pos + sz + 2 > lim { return 0; }
        if wb_body_len + sz > 524288 { return 0; }
        wb_body_append(hn_mem.items[c.ib_off + pos..c.ib_off + pos + sz]);
        pos += sz;
        if hn_mem.items[c.ib_off + pos] != 13 || hn_mem.items[c.ib_off + pos + 1] != 10 { return 0; }
        pos += 2;
    }
    return 0;
}

// ---- async request body completion callback (UM_WBENCH) ----

fn wb_post_finish(idx: i64, ui: i64) {
    var c .= hn_conns.items[idx];
    var r .= cq(c);
    var u .= up_pool.items[ui];
    let uri = rq_s(r, r.uri);
    let is_deser = uri == "/deserialization";
    let is_upload = uri == "/upload";
    var use_buf = false;
    if u.cb_spill && u.cb_fd >= 0 && u.cb_flen > 0 {
        use_buf = true;
        wb_body_reset();
        var pos: i64 = 0;
        var tmp: u8[8192] = [0; 8192];
        while pos < u.cb_flen {
            var want = u.cb_flen - pos;
            if want > 8192 { want = 8192; }
            let got = hio_pread(u.cb_fd, tmp[..want], pos);
            if got <= 0 { break; }
            wb_body_append(tmp[..got]);
            pos += got;
        }
    }
    let boff = u.cb_off;
    let blen = u.cb_len;
    u.phase = UP_DONE;
    hn_untimer(c);
    ho_reset();
    if is_deser {
        var cnt: i64 = 0;
        var sum: i64 = 0;
        let ok = if use_buf { wb_parse_deser(wb_body_buf[..wb_body_len], cnt, sum) }
                 else { wb_parse_deser(hn_mem.items[boff..boff + blen], cnt, sum) };
        let rc = if ok { wb_send_deser(r, cnt, sum) } else { wb_send_empty(r, 400) };
        up_client_run(idx, rc);
        return;
    }
    if is_upload {
        let crc = wb_parse_multipart_ctype(rq_hv(r, r.h_ctype), wb_bnd_buf);
        if crc != 0 {
            let rc = wb_send_empty(r, crc);
            up_client_run(idx, rc);
            return;
        }
        var has_bytes = false;
        var fb: i64 = 0;
        var lb: i64 = 0;
        var hex: u8[64] = [0; 64];
        let ok = if use_buf { wb_parse_upload(wb_body_buf[..wb_body_len], wb_bnd_buf[..], has_bytes, fb, lb, hex) }
                 else { wb_parse_upload(hn_mem.items[boff..boff + blen], wb_bnd_buf[..], has_bytes, fb, lb, hex) };
        let rc = if ok { wb_send_upload(r, has_bytes, fb, lb, hex[..]) } else { wb_send_empty(r, 400) };
        up_client_run(idx, rc);
        return;
    }
    let rc = wb_send_empty(r, 404);
    up_client_run(idx, rc);
}

fn wb_start_body(r: Req&) -> i64 {
    let ui = up_get(r.conn);
    var u .= up_pool.items[ui];
    u.loc = r.loc;
    u.phase = UP_IDLE;
    u.module = UM_WBENCH;
    return RC_UPSTREAM;
}

// ---- zero-alloc fast_dyn HTTP/1.1 entrypoint ----
// Serves clean GET /user/{id}, GET /serialization?seed=..., and empty POST /user directly through naati's
// fast_dyn path using Goose's stdlib json serializer. Percent-encoded URIs/queries, invalid inputs, HEAD,
// and Content-Type validated POSTs (/deserialization, /upload) return false to fall back to wb_handler.

fn wb_fast_dyn(method: i64, uri: const u8[:], args: const u8[:], req_body: const u8[:],
               out_status: i64&, out_ct: u8[..64]&, out_body: u8[>..<]&) -> bool {
    if method == M_GET {
        if uri.len == 14 && uri[..6] == "/user/" {
            let id = uri[6..14];
            for i in 8 {
                let ch = id[i];
                if ch < '0' || ch > '9' { return false; }
            }
            var out: u8[>..] = [];
            out.push('{');
            json::format_key(out, "id");
            json::format_string(out, id);
            out.push('}');
            out_status = 200;
            out_ct.clear();
            out_ct.append("application/json");
            out_body.clear();
            out_body.append(out[..]);
            return true;
        }
        if uri == "/serialization" {
            if args.len != 13 || args[..5] != "seed=" { return false; }
            let seed = args[5..13];
            for i in 8 {
                let ch = seed[i];
                if ch < 'a' || ch > 'z' { return false; }
            }
            var out: u8[>..] = [];
            out.push('[');
            for i in 100 {
                if i > 0 { out.push(','); }
                out.push('{');
                json::format_key(out, "seed");
                json::format_string(out, seed);
                out.push('}');
            }
            out.push(']');
            out_status = 200;
            out_ct.clear();
            out_ct.append("application/json");
            out_body.clear();
            out_body.append(out[..]);
            return true;
        }
        return false;
    }
    if method == M_POST && uri == "/user" && req_body.len == 0 {
        out_status = 200;
        out_ct.clear();
        out_ct.append("text/plain");
        out_body.clear();
        return true;
    }
    return false;
}

// ---- main location handler ----

fn wb_handler(r: Req&) -> i64 {
    let uri = rq_s(r, r.uri);
    if uri == "/user" {
        let drc = hn_discard_body(r);
        if drc != 0 { return drc; }
        if r.method != M_POST { return wb_send_empty(r, 405); }
        return wb_send_empty(r, 200);
    }
    if uri.len > 6 && uri[..6] == "/user/" {
        let drc = hn_discard_body(r);
        if drc != 0 { return drc; }
        if r.method != M_GET && r.method != M_HEAD { return wb_send_empty(r, 405); }
        let id = uri[6..];
        if id.len != 8 { return wb_send_empty(r, 400); }
        for i in 8 {
            let ch = id[i];
            if ch < '0' || ch > '9' { return wb_send_empty(r, 400); }
        }
        var out: u8[>..] = [];
        out.push('{');
        json::format_key(out, "id");
        json::format_string(out, id);
        out.push('}');
        return wb_send_json(r, out[..]);
    }
    if uri == "/serialization" {
        if r.method != M_GET && r.method != M_HEAD {
            let drc = hn_discard_body(r);
            if drc != 0 { return drc; }
            return wb_send_empty(r, 405);
        }
        return wb_handle_serialization(r);
    }
    if uri == "/deserialization" {
        if r.method != M_POST {
            let drc = hn_discard_body(r);
            if drc != 0 { return drc; }
            return wb_send_empty(r, 405);
        }
        // Check Content-Type before query/body parsing (malformed bodies with unsupported media type must return 415).
        if !wb_is_json_ctype(rq_hv(r, r.h_ctype)) {
            let _ = hn_discard_body(r);
            return wb_send_empty(r, 415);
        }
        if r.has_args {
            let _ = hn_discard_body(r);
            return wb_send_empty(r, 400);
        }
        var off: i64 = 0;
        var blen: i64 = 0;
        let kind = wb_try_inline_body(r, off, blen);
        if kind != 0 {
            var cnt: i64 = 0;
            var sum: i64 = 0;
            let ok = if kind == 1 { wb_parse_deser(hn_mem.items[off..off + blen], cnt, sum) }
                     else { wb_parse_deser(wb_body_buf[..wb_body_len], cnt, sum) };
            return if ok { wb_send_deser(r, cnt, sum) } else { wb_send_empty(r, 400) };
        }
        return wb_start_body(r);
    }
    if uri == "/upload" {
        if r.method != M_POST {
            let drc = hn_discard_body(r);
            if drc != 0 { return drc; }
            return wb_send_empty(r, 405);
        }
        // Check Content-Type and boundary before body parsing (unsupported media type -> 415, bad boundary -> 400).
        let crc = wb_parse_multipart_ctype(rq_hv(r, r.h_ctype), wb_bnd_buf);
        if crc != 0 {
            let _ = hn_discard_body(r);
            return wb_send_empty(r, crc);
        }
        var off: i64 = 0;
        var blen: i64 = 0;
        let kind = wb_try_inline_body(r, off, blen);
        if kind != 0 {
            var has_bytes = false;
            var fb: i64 = 0;
            var lb: i64 = 0;
            var hex: u8[64] = [0; 64];
            let ok = if kind == 1 { wb_parse_upload(hn_mem.items[off..off + blen], wb_bnd_buf[..], has_bytes, fb, lb, hex) }
                     else { wb_parse_upload(wb_body_buf[..wb_body_len], wb_bnd_buf[..], has_bytes, fb, lb, hex) };
            return if ok { wb_send_upload(r, has_bytes, fb, lb, hex[..]) } else { wb_send_empty(r, 400) };
        }
        return wb_start_body(r);
    }
    let drc = hn_discard_body(r);
    if drc != 0 { return drc; }
    return wb_send_empty(r, 404);
}
