package routes

import (
	"go.laravel.com/config"
	"go.laravel.com/routing"
	"go.laravel.com/web"

	"app/handlers/deserialization"
	"app/handlers/serialization"
	"app/handlers/upload"
	"app/handlers/user"
	"app/handlers/welcome"
)

// Bare registers the benchmark's stateless routes.
func Bare(route *routing.Router, cfg *config.Config) {
	route.Get("/", welcome.Show)
	route.Get("/user/{id}", user.Show)
	route.Post("/user", user.Store)
	route.Get("/serialization", serialization.Show)
	// The JSON body of the scenario holds more members than the thousand
	// fields Laravel accepts by default, so the route raises the limit.
	route.Post("/deserialization", deserialization.Store).
		Middleware(deserialization.RequireJSON).
		Limits(web.Limits{Fields: 2000})
	route.Post("/upload", upload.Store).Middleware(upload.RequireMultipart)
}
