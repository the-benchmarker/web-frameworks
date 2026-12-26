package main

import (
	"errors"
	"io"
	"log"
	"net/http"
	"os"
	"strconv"

	"github.com/aerogo/aero"
)

func main() {
	app := aero.New()
	app.Config.Ports.HTTP = 3000
	app.Config.Ports.HTTPS = 0
	app.Config.GZip = false

	app.Get("/", empty)
	app.Post("/user", empty)
	app.Get("/user/:id", user)
	app.Get("/serialization", serialization)
	app.Post("/deserialization", deserialization)
	app.Post("/upload", upload)

	// Aero's Run and ListenAndServe methods always print a startup message.
	// Serve the same Aero handler directly so application and HTTP error logs
	// can both be disabled as required by the benchmark contract.
	server := &http.Server{
		Addr:              ":" + strconv.Itoa(app.Config.Ports.HTTP),
		Handler:           app,
		ErrorLog:          log.New(io.Discard, "", 0),
		ReadHeaderTimeout: app.Config.Timeouts.ReadHeader,
		WriteTimeout:      app.Config.Timeouts.Write,
		IdleTimeout:       app.Config.Timeouts.Idle,
	}
	if err := server.ListenAndServe(); err != nil && !errors.Is(err, http.ErrServerClosed) {
		os.Exit(1)
	}
}

func empty(ctx aero.Context) error {
	return ctx.String("")
}
