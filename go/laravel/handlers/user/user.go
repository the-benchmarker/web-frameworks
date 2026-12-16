package user

import (
	"net/http"

	"go.laravel.com/web"
)

type response struct {
	ID string `json:"id"`
}

// Show answers the route that reads an ID from the path.
func Show(r *web.Request) *web.Response {
	id := r.PathValue("id")
	if !valid(id) {
		return web.Abort(http.StatusBadRequest)
	}

	return web.JSON(response{ID: id})
}

// Store answers the route that creates a user.
func Store(r *web.Request) *web.Response {
	return web.Text("")
}

// valid reports whether id is the eight ASCII digits the scenario requires.
func valid(id string) bool {
	if len(id) != 8 {
		return false
	}

	for i := 0; i < len(id); i++ {
		if id[i] < '0' || id[i] > '9' {
			return false
		}
	}

	return true
}
