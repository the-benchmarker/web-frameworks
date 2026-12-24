package main

import (
    "net/http"
    "os"
    "goyave.dev/goyave/v5"
    "goyave.dev/goyave/v5/slog"
)

func register(_ *goyave.Server, router *goyave.Router) {
    registerRoutes(func(method, path string, handler http.HandlerFunc) {
        h := func(w *goyave.Response, req *goyave.Request) {
            fromHTTP(handler, w, req.Request(), req.RouteParams["id"])
        }
        if method == "GET" { router.Get(path, h) } else { router.Post(path, h) }
    })
}
func main() {
    server, err := goyave.New(goyave.Options{Logger: slog.DiscardLogger()})
    if err != nil { os.Exit(1) }
    server.RegisterSignalHook()
    server.RegisterRoutes(register)
    if server.Start() != nil { os.Exit(1) }
}
