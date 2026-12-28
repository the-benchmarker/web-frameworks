package main

import (
	"io"
	"log"

	"github.com/savsgio/atreugo/v11"
)

func showEmpty(ctx *atreugo.RequestCtx) error {
	return nil
}

func showID(ctx *atreugo.RequestCtx) error {
	return serveUser(ctx)
}

func main() {
	server := atreugo.New(atreugo.Config{
		Addr:                         ":3000",
		DisablePreParseMultipartForm: true,
		Logger:                       log.New(io.Discard, "", 0),
	})

	server.GET("/", showEmpty)
	server.GET("/user/{id}", showID)
	server.POST("/user", showEmpty)
	server.GET("/serialization", serialization)
	server.POST("/deserialization", deserialization)
	server.POST("/upload", upload)

	_ = server.ListenAndServe()
}
