// Web Frameworks Benchmark (v1) handler module for naati.
// Routes:
//   GET  /          -> 200 "" (handled by naati's native return fast path in naati.conf)
//   POST /user      -> 200 ""
//   GET  /user/:id  -> 200 <id>
import std;
import http.hreq;
import http.hstate;
import http.hout;
import http.hmods;
import http.hconn;

fn wb_send_empty(r: Req&, status: i64) -> i64 {
    r.o_status = status;
    r.o_clen = 0;
    r.o_ctype = rq_add(r, "text/plain");
    var done = false;
    let rc = hm_send_header(r, done);
    if done { return rc; }
    return RC_OK;
}

fn wb_send_uri_slice(r: Req&, off: i64, len: i64) -> i64 {
    r.o_status = 200;
    r.o_clen = len;
    r.o_ctype = rq_add(r, "text/plain");
    var done = false;
    let rc = hm_send_header(r, done);
    if done { return rc; }
    if len > 0 { ho_buf.append(rq_s(r, RStr { off: off, len: len })); }
    return RC_OK;
}

fn wb_handler(r: Req&) -> i64 {
    let drc = hn_discard_body(r);
    if drc != 0 { return drc; }
    let uri = rq_s(r, r.uri);
    if uri == "/user" {
        if r.method != M_POST { return wb_send_empty(r, 405); }
        return wb_send_empty(r, 200);
    }
    if uri.len > 6 && uri[..6] == "/user/" {
        if r.method != M_GET && r.method != M_HEAD { return wb_send_empty(r, 405); }
        let id = uri[6..];
        for i in id.len {
            if id[i] == '/' { return wb_send_empty(r, 404); }
        }
        return wb_send_uri_slice(r, r.uri.off + 6, r.uri.len - 6);
    }
    return wb_send_empty(r, 404);
}
