package main

import (
    "log"
    "net/http"
    "github.com/jwilner/rte"
)

func main() {
    routes := make(map[string]http.HandlerFunc)
    registerRoutes(func(method, path string, handler http.HandlerFunc) { routes[method+" "+path] = handler })
    dynamic := func(w http.ResponseWriter, r *http.Request, id string) {
        r.SetPathValue("id", id)
        routes["GET /user/{id}"](w, r)
    }
    handler := rte.Must(rte.Routes(
        "GET /", func(w http.ResponseWriter, r *http.Request) { routes["GET /"](w, r) },
        "GET /user/:id", dynamic,
        "POST /user", func(w http.ResponseWriter, r *http.Request) { routes["POST /user"](w, r) },
        "GET /serialization", func(w http.ResponseWriter, r *http.Request) { routes["GET /serialization"](w, r) },
        "POST /deserialization", func(w http.ResponseWriter, r *http.Request) { routes["POST /deserialization"](w, r) },
        "POST /upload", func(w http.ResponseWriter, r *http.Request) { routes["POST /upload"](w, r) },
    ))
    log.Fatal(http.ListenAndServe(":3000", handler))
}
