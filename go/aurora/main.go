package main

import (
    "fmt"
    "net/http"
    "strings"
    "gitee.com/aurora-engine/aurora"
)

type Server struct { *aurora.Engine }

func (*Server) Server() {}

func (server *Server) Router() {
    registerRoutes(func(method, path string, handler http.HandlerFunc) {
        h := func(w http.ResponseWriter, req *http.Request) {
            id := ""
            if path == "/user/{id}" { id = strings.TrimPrefix(req.URL.Path, "/user/") }
            fromHTTP(handler, w, req, id)
        }
        if method == "GET" { server.Get(path, h) } else { server.Post(path, h) }
    })
}

func main() {
    if err := aurora.Run(&Server{aurora.New()}); err != nil { fmt.Println(err) }
}
