package serialization

import (
	"net/http"
	"net/url"

	"go.laravel.com/web"
)

type item struct {
	Seed string `json:"seed"`
}

// Show answers the route that serializes a seed.
func Show(r *web.Request) *web.Response {
	values, err := url.ParseQuery(r.URL.RawQuery)
	if err != nil {
		return web.Abort(http.StatusBadRequest)
	}

	seeds, ok := values["seed"]
	if !ok || len(values) != 1 || len(seeds) != 1 || !valid(seeds[0]) {
		return web.Abort(http.StatusBadRequest)
	}

	items := make([]item, 100)
	for i := 0; i < len(items); i++ {
		items[i] = item{Seed: seeds[0]}
	}

	return web.JSON(items)
}

// valid reports whether seed is the eight lowercase ASCII letters the
// scenario requires.
func valid(seed string) bool {
	if len(seed) != 8 {
		return false
	}

	for i := 0; i < len(seed); i++ {
		if seed[i] < 'a' || seed[i] > 'z' {
			return false
		}
	}

	return true
}
