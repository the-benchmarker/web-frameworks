package main

import (
    "log"
    "net/http"
    "runtime"
    "github.com/Snocko-main/gogo"
)

func main() {
    runtime.LockOSThread()
    defer runtime.UnlockOSThread()
    app, err := gogo.NewApp()
    if err != nil { log.Fatal(err) }
    defer app.Close()
    registerRoutes(func(method, path string, handler http.HandlerFunc) {
        send := func(res *gogo.Response, req *gogo.Request, body []byte) {
            uri := req.URL()
            if query := req.Query(); query != "" { uri += "?" + query }
            headers := make(http.Header)
            req.Headers(func(k, v string) bool { headers.Add(k, v); return true })
            id := ""
            if path == "/user/{id}" { id = req.Parameter(0) }
            out := collect(handler, method, uri, id, headers, body)
            res.Send(out.status, out.headers.Get("Content-Type"), out.body.String())
        }
        if method == "GET" { app.Get(routePath(path), func(res *gogo.Response, req *gogo.Request) { send(res, req, nil) }) } else if path == "/user" { app.Post(path, func(res *gogo.Response, req *gogo.Request) { send(res, req, nil) }) } else { app.PostAsync(path, 20 << 20, send) }
    })
    if !app.Listen(3000) { log.Fatal("failed to listen on :3000") }
    app.Run()
}
