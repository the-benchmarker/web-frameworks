package main

import (
 "net/http"
 "github.com/aerogo/aero"
)

func main() {
    app := aero.New()
    app.Config.Ports.HTTP = 3000
    registerRoutes(func(method, path string, handler http.HandlerFunc) {
        h := func(ctx aero.Context) error {
            id := ""
            if path == "/user/{id}" { id = ctx.Get("id") }
            fromHTTP(handler, ctx.Response().Internal(), ctx.Request().Internal(), id)
            return nil
        }
        if method == "GET" { app.Get(routePath(path), h) } else { app.Post(routePath(path), h) }
    })
    app.Run()
}
