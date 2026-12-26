package main

import (
	"io"

	"github.com/flamego/flamego"
)

func main() {
	f := flamego.NewWithLogger(io.Discard)
	f.Get("/", func(flamego.Context) {})
	f.Post("/user", func(flamego.Context) {})
	f.Get("/user/{id}", user)
	f.Get("/serialization", serialization)
	f.Post("/deserialization", deserialization)
	f.Post("/upload", upload)
	f.Run(3000)
}
