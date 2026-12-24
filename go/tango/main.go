package main

import (
    "net/http"
    "gitea.com/lunny/tango"
)

func main() {
    app := tango.New(tango.Recovery(false), tango.Param())
    registerRoutes(func(method, path string, handler http.HandlerFunc) {
        h := func(ctx *tango.Context) {
            id := ""
            if path == "/user/{id}" { id = ctx.Params().Get(":id") }
            fromHTTP(handler, ctx.ResponseWriter, ctx.Req(), id)
        }
        if method == "GET" { app.Get(routePath(path), h) } else { app.Post(routePath(path), h) }
    })
    app.Run()
}
