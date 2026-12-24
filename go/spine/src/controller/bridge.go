package controller

import (
    "context"
    "bytes"
    "io"
    "net/http"
    "strings"
    httpcontract "github.com/NARUBROWN/spine/contract/http"
    "github.com/NARUBROWN/spine/pkg/api"
    spinecontext "github.com/NARUBROWN/spine/pkg/spine"
    "github.com/NARUBROWN/spine/pkg/httpx"
    "encoding/json"
)

type requestKey struct{}
type requestContext struct { httpcontract.HTTPContext }
func (r requestContext) Context() context.Context {
    return context.WithValue(r.HTTPContext.Context(), requestKey{}, r.HTTPContext)
}
type requestFactory struct { httpcontract.Factory }
func WithRequestContext(factory httpcontract.Factory) httpcontract.Factory { return requestFactory{factory} }
func (f requestFactory) New(config httpcontract.Config) (httpcontract.HTTPAdapter, error) {
    execute := config.Execute
    config.Execute = func(req httpcontract.HTTPContext) error { return execute(requestContext{req}) }
    return f.Factory.New(config)
}

type BenchmarkController struct{}
func (*BenchmarkController) Constructor() *BenchmarkController { return &BenchmarkController{} }
func (*BenchmarkController) RegisterRoutes(r *api.Registry) {
    registerRoutes(func(method, path string, handler http.HandlerFunc) {
        if path == "/" || path == "/user" {
            empty := func() httpx.Response[string] { return httpx.Response[string]{Body: ""} }
            if method == "GET" { r.GET(path, empty) } else { r.POST(path, empty) }
            return
        }
        h := func(ctx spinecontext.Ctx) (httpx.Response[json.RawMessage], error) {
            req := ctx.ExecutionContext().Context().Value(requestKey{}).(httpcontract.HTTPContext)
            uri := req.RawPath()
            if query := req.RawQuery(); query != "" { uri += "?" + query }
            native, err := http.NewRequest(method, "http://localhost"+uri, io.NopCloser(req.Body()))
            if err != nil { return httpx.Response[json.RawMessage]{Options: httpx.ResponseOptions{Status:400}}, nil }
            native.Header = http.Header(req.Headers())
            if path == "/user/{id}" {
                view, ok := ctx.HTTPRequestContext()
                if ok { native.SetPathValue("id", view.Param("id")) }
            }
            out := &responseWriter{headers:make(http.Header)}
            handler(out, native)
            if out.status == 0 { out.status = 200 }
            headers := make(map[string]string)
            for key, values := range out.headers { if len(values)>0 { headers[key]=values[0] } }
            return httpx.Response[json.RawMessage]{Body:json.RawMessage(out.body.Bytes()),Options:httpx.ResponseOptions{Status:out.status,Headers:headers}}, nil
        }
        route := strings.ReplaceAll(path, "{id}", ":id")
        if method == "GET" { r.GET(route, h) } else { r.POST(route, h) }
    })
}
type responseWriter struct { headers http.Header; status int; body bytes.Buffer }
func (w *responseWriter) Header() http.Header { return w.headers }
func (w *responseWriter) WriteHeader(s int) { if w.status == 0 { w.status = s } }
func (w *responseWriter) Write(b []byte) (int,error) { if w.status == 0 { w.status = 200 }; return w.body.Write(b) }
