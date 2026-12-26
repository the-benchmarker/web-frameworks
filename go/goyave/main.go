package main

import (
	"os"

	"goyave.dev/goyave/v5"
	"goyave.dev/goyave/v5/slog"
)

func registerRoutes(server *goyave.Server, router *goyave.Router) {
	router.Get("/", handleEmpty)
	router.Post("/user", handleEmpty)
	router.Get("/user/{id}", handleUser)
	router.Get("/serialization", handleSerialization)
	router.Post("/deserialization", handleDeserialization)
	router.Post("/upload", handleUpload)
}

func main() {
	server, err := goyave.New(goyave.Options{
		Logger: slog.DiscardLogger(),
	})
	if err != nil {
		os.Exit(1)
	}

	server.RegisterSignalHook()
	server.RegisterRoutes(registerRoutes)

	if err := server.Start(); err != nil {
		os.Exit(1)
	}
}
