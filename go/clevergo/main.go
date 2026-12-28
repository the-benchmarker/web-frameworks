package main

import (
	"io"
	"log"
	"net/http"

	"clevergo.tech/clevergo"
)

func empty(*clevergo.Context) error { return nil }

func user(c *clevergo.Context) error {
	serveUser(c.Response, c.Request, c.Params.String("id"))
	return nil
}

func main() {
	app := clevergo.Pure()
	app.Get("/", empty)
	app.Post("/user", empty)
	app.Get("/user/:id", user)
	app.Get("/serialization", serialization)
	app.Post("/deserialization", deserialization)
	app.Post("/upload", upload)

	server := http.Server{
		Addr:     ":3000",
		Handler:  app,
		ErrorLog: log.New(io.Discard, "", 0),
	}
	_ = server.ListenAndServe()
}
