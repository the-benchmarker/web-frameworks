package main

import (
	"context"
	"io"
	"log"
	"net/http"

	"github.com/guregu/kami"
)

func main() {
	kami.Get("/", empty)
	kami.Post("/user", empty)
	kami.Get("/user/:id", user)
	kami.Get("/serialization", serialization)
	kami.Post("/deserialization", deserialization)
	kami.Post("/upload", upload)
	server := &http.Server{Addr: ":3000", Handler: kami.Handler(), ErrorLog: log.New(io.Discard, "", 0)}
	_ = server.ListenAndServe()
}

func empty(context.Context, http.ResponseWriter, *http.Request) {}

func user(ctx context.Context, w http.ResponseWriter, r *http.Request) {
	serveUser(w, r, kami.Param(ctx, "id"))
}
