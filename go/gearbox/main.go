package main

import (
    "net/http"
    "log"
    "github.com/gogearbox/gearbox"
)

func main() {
    app := gearbox.New(&gearbox.Settings{Prefork: false, DisableStartupMessage: true})
    registerRoutes(func(method, path string, handler http.HandlerFunc) {
        h := func(ctx gearbox.Context) {
            native := ctx.Context()
            id := ""
            if path == "/user/{id}" { id = ctx.Param("id") }
            headers := copyHeaders(native.Request.Header.VisitAll)
            out := collect(handler, method, string(native.Request.URI().RequestURI()), id, headers, native.Request.Body())
            native.Response.SetStatusCode(out.status)
            for k, values := range out.headers { for _, v := range values { native.Response.Header.Set(k, v) } }
            native.Response.SetBody(out.body.Bytes())
        }
        if method == "GET" { app.Get(routePath(path), h) } else { app.Post(routePath(path), h) }
    })
    log.Fatal(app.Start(":3000"))
}
