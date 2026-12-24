package main

import (
    "bytes"
    "context"
    "io"
    "net/http"
    "strings"
    "github.com/cloudwego/hertz/pkg/app"
    "github.com/cloudwego/hertz/pkg/app/server"
    "github.com/cloudwego/hertz/pkg/common/hlog"
)

func main() {
    hlog.SetOutput(io.Discard)
    server := server.New(server.WithHostPorts(":3000"),
        server.WithDisableHeaderNamesNormalizing(true), server.WithDisablePrintRoute(true))
    registerRoutes(func(method, path string, handler http.HandlerFunc) {
        dynamic := path == "/user/{id}"
        path = strings.ReplaceAll(path, "{id}", ":id")
        h := func(_ context.Context, ctx *app.RequestContext) {
            req, err := http.NewRequest(method, "http://localhost"+string(ctx.Request.URI().RequestURI()),
                bytes.NewReader(ctx.Request.Body()))
            if err != nil { ctx.SetStatusCode(400); return }
            ctx.Request.Header.VisitAll(func(key, value []byte) { req.Header.Add(string(key), string(value)) })
            if dynamic { req.SetPathValue("id", ctx.Param("id")) }
            result := &responseBuffer{header: make(http.Header)}
            handler(result, req)
            if result.status == 0 { result.status = http.StatusOK }
            ctx.Response.SetStatusCode(result.status)
            for key, values := range result.header { for _, value := range values { ctx.Response.Header.Add(key, value) } }
            ctx.Response.SetBody(result.body.Bytes())
        }
        if method == "GET" { server.GET(path, h) } else { server.POST(path, h) }
    })
    server.Spin()
}
