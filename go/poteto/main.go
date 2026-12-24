package main

import (
    "net/http"
    "strings"
    "github.com/poteto0/poteto"
)

func main() {
    app := poteto.NewWithOption(poteto.PotetoOption{WithRequestId: false, ListenerNetwork: "tcp"})
    registerRoutes(func(method, path string, handler http.HandlerFunc) {
        dynamic := path == "/user/{id}"
        path = strings.ReplaceAll(path, "{id}", ":id")
        h := func(ctx poteto.Context) error {
            req := ctx.GetRequest()
            if dynamic {
                id, _ := ctx.PathParam("id")
                req.SetPathValue("id", id)
            }
            handler(ctx.GetResponse(), req)
            return nil
        }
        if method == "GET" { _ = app.GET(path, h) } else { _ = app.POST(path, h) }
    })
    app.Run(":3000")
}
