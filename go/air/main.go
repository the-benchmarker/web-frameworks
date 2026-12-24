package main

import (
    "io"
    "log"
    "net/http"
    "strings"

    "github.com/aofei/air"
)

func main() {
    app := air.Default
    app.ErrorLogger = log.New(io.Discard, "", 0)
    app.Address = ":3000"
    registerRoutes(func(method, path string, handler http.HandlerFunc) {
        dynamic := path == "/user/{id}"
        path = strings.ReplaceAll(path, "{id}", ":id")
        h := air.WrapHTTPHandler(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
            if dynamic {
                r.SetPathValue("id", strings.TrimPrefix(r.URL.Path, "/user/"))
            }
            handler(w, r)
        }))
        if method == "GET" { app.GET(path, h) } else { app.POST(path, h) }
    })
    _ = app.Serve()
}
