package main

import (
    "net/http"
    "github.com/gramework/gramework"
)

func main() {
    app := gramework.New()
    registerRoutes(func(method, path string, handler http.HandlerFunc) {
        h := func(ctx *gramework.Context) {
            id := ""
            if path == "/user/{id}" { id = ctx.RouteArg("id") }
            headers := copyHeaders(ctx.Request.Header.VisitAll)
            out := collect(handler, method, string(ctx.Request.URI().RequestURI()), id, headers, ctx.Request.Body())
            ctx.SetStatusCode(out.status)
            for k, values := range out.headers { for _, v := range values { ctx.Response.Header.Set(k, v) } }
            ctx.Response.SetBody(out.body.Bytes())
        }
        if method == "GET" { app.GET(routePath(path), h) } else { app.POST(routePath(path), h) }
    })
    app.ListenAndServe()
}
