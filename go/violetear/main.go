package main

import (
	"io"
	"log"
	"net/http"
	"time"

	"github.com/nbari/violetear"
)

func main() {
	router := violetear.New()
	router.AddRegex(":id", `\d+`)
	router.HandleFunc("/", empty, "GET")
	router.HandleFunc("/user/:id", func(w http.ResponseWriter, r *http.Request) { serveUser(w, r, violetear.GetParam("id", r)) }, "GET")
	router.HandleFunc("/user", empty, "POST")
	router.HandleFunc("/serialization", serialization, "GET")
	router.HandleFunc("/deserialization", deserialization, "POST")
	router.HandleFunc("/upload", upload, "POST")
	server := &http.Server{Addr: ":3000", Handler: router, ErrorLog: log.New(io.Discard, "", 0), ReadTimeout: 5 * time.Second, WriteTimeout: 7 * time.Second, MaxHeaderBytes: 1 << 20}
	_ = server.ListenAndServe()
}

func empty(http.ResponseWriter, *http.Request) {}
