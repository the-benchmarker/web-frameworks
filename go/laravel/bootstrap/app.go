package bootstrap

import (
	laravel "go.laravel.com"
	"go.laravel.com/config"
	"go.laravel.com/middleware"

	"app/routes"
)

// Options configures the benchmark application. The contract's routes are
// stateless, so they run in Laravel's bare route group, without the web
// middleware stack's sessions, encrypted cookies, and CSRF checks.
func Options() laravel.Options {
	return laravel.Options{
		Routes: laravel.Routes{
			Bare: routes.Bare,
		},
		Middleware: func(m *laravel.Middleware, cfg *config.Config) {
			// The server answers on whichever host the benchmark reaches it
			// on, so the trusted host check must not reject those requests.
			m.Replace(middleware.TrustHosts{Hosts: []string{"*"}})
		},
	}
}
