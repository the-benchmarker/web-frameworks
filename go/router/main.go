package main

import (
    "log"
    "net/http"
    "github.com/fasthttp/router"
    "github.com/valyala/fasthttp"
)

func main() {
    app := router.New()
    registerRoutes(func(method, path string, handler http.HandlerFunc) {
        h := fastBridge(handler, path == "/user/{id}")
        if method == "GET" { app.GET(path, h) } else { app.POST(path, h) }
    })
    log.Fatal(fasthttp.ListenAndServe(":3000", app.Handler))
}
