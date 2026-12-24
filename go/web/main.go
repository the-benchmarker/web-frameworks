package main

import (
    "io"
    "net/http"
    "git.urbach.dev/go/web"
)

func main() {
    server := web.NewServer()
    registerRoutes(func(method, path string, handler http.HandlerFunc) {
        h := func(ctx web.Context) error {
            req := ctx.Request()
            body, err := io.ReadAll(req)
            if err != nil { ctx.Status(400); return nil }
            uri := req.Path()
            if query := string(req.Query()); query != "" { uri += "?" + query }
            headers := make(http.Header)
            headers.Set("Content-Type", req.Header("Content-Type"))
            id := ""
            if path == "/user/{id}" { id = req.Param("id") }
            out := collect(handler, method, uri, id, headers, body)
            response := ctx.Response()
            response.SetStatus(out.status)
            for k, values := range out.headers { for _, v := range values { response.SetHeader(k, v) } }
            response.SetBody(out.body.Bytes())
            return nil
        }
        if method == "GET" { server.Get(routePath(path), h) } else { server.Post(routePath(path), h) }
    })
    server.Run(":3000")
}
