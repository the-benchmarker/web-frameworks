package main

import (
    "net/http"
    "github.com/gogf/gf/v2/frame/g"
)

func main() {
    server := g.Server()
    server.SetAccessLogEnabled(false)
    server.SetErrorLogEnabled(false)
    server.SetLogStdout(false)
    server.SetDumpRouterMap(false)
    mux := http.NewServeMux()
    registerRoutes(func(method, path string, handler http.HandlerFunc) {
        if path == "/" { path = "/{$}" }
        mux.HandleFunc(method+" "+path, handler)
    })
    server.SetHandler(mux.ServeHTTP)
    server.SetPort(3000)
    server.Run()
}
