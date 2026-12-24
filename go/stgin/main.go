package main

import (
    "net/http"
    "strings"
    "github.com/AminMal/stgin"
)

type entity struct { data []byte; contentType string }
func (e entity) Bytes() ([]byte, error) { return e.data, nil }
func (e entity) ContentType() string { return e.contentType }

func main() {
    server := stgin.NewServer(":3000")
    registerRoutes(func(method, path string, handler http.HandlerFunc) {
        h := func(req stgin.RequestContext) stgin.Status {
            id := ""
            if path == "/user/{id}" { id = req.PathParams.MustGet("id") }
            out := &resultWriter{headers: make(http.Header)}
            fromHTTP(handler, out, req.Underlying, id)
            if out.status == 0 { out.status = 200 }
            return stgin.CreateResponse(out.status, entity{out.body.Bytes(), out.headers.Get("Content-Type")})
        }
        path = strings.ReplaceAll(path, "{id}", "$id")
        if method == "GET" { server.AddRoutes(stgin.GET(path, h)) } else { server.AddRoutes(stgin.POST(path, h)) }
    })
    server.Start()
}
