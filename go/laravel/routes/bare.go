package routes

import (
	"go.laravel.com/config"
	"go.laravel.com/routing"

	"app/handlers/user"
	"app/handlers/welcome"
)

// Bare registers the benchmark's stateless routes.
func Bare(route *routing.Router, cfg *config.Config) {
	route.Get("/", welcome.Show)
	route.Get("/user/{id}", user.Show)
	route.Post("/user", user.Store)
}
