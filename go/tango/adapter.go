package main

import (
    "bytes"
    "io"
    "net/http"
    "strings"
)

type resultWriter struct {
    headers http.Header
    status int
    body bytes.Buffer
}
func (w *resultWriter) Header() http.Header { return w.headers }
func (w *resultWriter) WriteHeader(status int) { if w.status == 0 { w.status = status } }
func (w *resultWriter) Write(data []byte) (int, error) {
    if w.status == 0 { w.status = http.StatusOK }
    return w.body.Write(data)
}
func collect(h http.HandlerFunc, method, uri, id string, headers http.Header, body []byte) *resultWriter {
    out := &resultWriter{headers: make(http.Header)}
    req, err := http.NewRequest(method, "http://localhost"+uri, bytes.NewReader(body))
    if err != nil { out.WriteHeader(400); return out }
    req.Header = headers
    if id != "" { req.SetPathValue("id", id) }
    h(out, req)
    if out.status == 0 { out.status = http.StatusOK }
    return out
}
func fromHTTP(h http.HandlerFunc, w http.ResponseWriter, req *http.Request, id string) {
    if id != "" { req.SetPathValue("id", id) }
    h(w, req)
}
func routePath(path string) string { return strings.ReplaceAll(path, "{id}", ":id") }
func copyHeaders(visit func(func([]byte, []byte))) http.Header {
    headers := make(http.Header)
    visit(func(key, value []byte) { headers.Add(string(key), string(value)) })
    return headers
}
var _ io.Writer = (*resultWriter)(nil)
