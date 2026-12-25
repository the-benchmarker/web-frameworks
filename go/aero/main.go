package main

import "github.com/aerogo/aero"

func main() {
	app := aero.New()
	app.Config.Ports.HTTP = 3000
	app.Config.GZip = false

	app.Get("/", func(aero.Context) error { return nil })
	app.Post("/user", func(aero.Context) error { return nil })
	app.Get("/user/:id", func(ctx aero.Context) error { return serve(ctx, "user") })
	app.Get("/serialization", func(ctx aero.Context) error { return serve(ctx, "serialization") })
	app.Post("/deserialization", func(ctx aero.Context) error { return serve(ctx, "deserialization") })
	app.Post("/upload", func(ctx aero.Context) error { return serve(ctx, "upload") })

	app.Run()
}
