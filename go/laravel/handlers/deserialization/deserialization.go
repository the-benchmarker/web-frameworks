package deserialization

import (
	"encoding/json/jsontext"
	"math"
	"net/http"
	"strconv"
	"strings"

	"go.laravel.com/web"
)

// RequireJSON rejects a request that does not carry a JSON body. The
// framework reads the body before the route runs, so the media type is
// checked by middleware to answer 415 instead of a parse error.
var RequireJSON web.Middleware = web.MiddlewareFunc(func(r *web.Request, next web.Next) *web.Response {
	if !isJSON(r.Header.Get("Content-Type")) {
		return web.Abort(http.StatusUnsupportedMediaType)
	}

	return next(r)
})

type item struct {
	// ID keeps the raw JSON value, so a number is told apart from null,
	// a string, or a boolean.
	ID jsontext.Value `json:"id"`
}

type payload struct {
	Items []item `json:"items"`
}

type response struct {
	Count    int   `json:"count"`
	Checksum int64 `json:"checksum"`
}

// Store answers the route that parses a JSON body.
func Store(r *web.Request) *web.Response {
	if r.URL.RawQuery != "" {
		return web.Abort(http.StatusBadRequest)
	}

	var body payload
	if err := r.JSONInto(&body); err != nil {
		return web.Abort(http.StatusBadRequest)
	}

	if len(body.Items) != 100 {
		return web.Abort(http.StatusBadRequest)
	}

	checksum := int64(0)
	for _, it := range body.Items {
		id, ok := identifier(it.ID)
		if !ok {
			return web.Abort(http.StatusBadRequest)
		}

		checksum += id
	}

	return web.JSON(response{Count: len(body.Items), Checksum: checksum})
}

// isJSON reports whether the content type is one of the JSON media types the
// scenario accepts.
func isJSON(contentType string) bool {
	base, _, _ := strings.Cut(contentType, ";")
	base = strings.ToLower(strings.TrimSpace(base))

	switch base {
	case "application/json", "text/x-json", "application/jsonrequest":
		return true
	}

	return strings.HasSuffix(base, "+json")
}

// identifier returns the ID a raw JSON value holds. The scenario requires an
// integral number between 0 and 1000000, so 2 and 2.0 are numbers and null,
// "2", and true are not.
func identifier(raw jsontext.Value) (int64, bool) {
	text := strings.TrimSpace(string(raw))
	if text == "" {
		return 0, false
	}

	switch text[0] {
	case '"', '{', '[', 't', 'f', 'n':
		return 0, false
	}

	value, err := strconv.ParseFloat(text, 64)
	if err != nil || math.IsInf(value, 0) || value != math.Trunc(value) {
		return 0, false
	}

	if value < 0 || value > 1000000 {
		return 0, false
	}

	return int64(value), true
}
