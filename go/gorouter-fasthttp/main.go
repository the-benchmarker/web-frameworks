package main

import (
    "log"
    "net/http"
    "github.com/valyala/fasthttp"
    "github.com/vardius/gorouter/v5"
)

func main() {
    app := gorouter.NewFastHTTPRouter()
    registerRoutes(func(method, path string, handler http.HandlerFunc) {
        h := fastBridge(handler, path == "/user/{id}")
        if method == "GET" { app.GET(path, h) } else { app.POST(path, h) }
    })
    log.Fatal(fasthttp.ListenAndServe(":3000", app.HandleFastHTTP))
}
