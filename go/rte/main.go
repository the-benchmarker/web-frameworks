package main

import (
	"io"
	"log"
	"net/http"

	"github.com/jwilner/rte"
)

func main() {
	handler := rte.Must(rte.Routes(
		"GET /", empty,
		"/user", rte.Routes(
			"POST", empty,
			"GET /:id", func(w http.ResponseWriter, r *http.Request, id string) { serveUser(w, r, id) },
		),
		"GET /serialization", serialization,
		"POST /deserialization", deserialization,
		"POST /upload", upload,
	))
	server := &http.Server{Addr: ":3000", Handler: handler, ErrorLog: log.New(io.Discard, "", 0)}
	_ = server.ListenAndServe()
}

func empty(http.ResponseWriter, *http.Request) {}
