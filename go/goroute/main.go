package main

import (
	"io"
	"log"
	"net/http"

	"github.com/goroute/route"
)

func main() {
	mux := route.NewServeMux()
	mux.GET("/", func(c route.Context) error { return nil })
	mux.POST("/user", func(c route.Context) error { return nil })
	mux.GET("/user/:id", func(c route.Context) error { return serveUser(c, c.Param("id")) })
	mux.GET("/serialization", serialization)
	mux.POST("/deserialization", deserialization)
	mux.POST("/upload", upload)
	server := &http.Server{Addr: ":3000", Handler: mux, ErrorLog: log.New(io.Discard, "", 0)}
	_ = server.ListenAndServe()
}
