package user

import (
	"go.laravel.com/web"
)

// Show answers the route that reads an ID from the path.
func Show(r *web.Request) *web.Response {
	return web.Text(r.PathValue("id"))
}

// Store answers the route that creates a user.
func Store(r *web.Request) *web.Response {
	return web.Text("")
}
