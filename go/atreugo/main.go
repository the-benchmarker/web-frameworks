package main

import (
    "log"
    "net/http"
    "github.com/savsgio/atreugo/v11"
)

func main() {
    app := atreugo.New(atreugo.Config{Addr: ":3000"})
    registerRoutes(func(method, path string, handler http.HandlerFunc) {
        fast := fastBridge(handler, path == "/user/{id}")
        h := func(c *atreugo.RequestCtx) error { fast(c.RequestCtx); return nil }
        if method == "GET" { app.GET(path, h) } else { app.POST(path, h) }
    })
    log.Fatal(app.ListenAndServe())
}
