package main

import (
	"io"
	"log"
	"net/http"
	"net/url"

	"github.com/uptrace/bunrouter"
)

func routes() *bunrouter.Router {
	router := bunrouter.New()
	empty := func(http.ResponseWriter, bunrouter.Request) error { return nil }
	router.GET("/", empty)
	router.POST("/user", empty)
	router.GET("/user/:id", func(w http.ResponseWriter, req bunrouter.Request) error {
		id := req.Param("id")
		if req.URL.RawPath != "" {
			var err error
			id, err = url.PathUnescape(id)
			if err != nil {
				badRequest(w)
				return nil
			}
		}
		if !asciiRange(id, '0', '9') {
			badRequest(w)
			return nil
		}
		writeJSON(w, map[string]string{"id": id})
		return nil
	})
	router.GET("/serialization", wrap(serialization))
	router.POST("/deserialization", wrap(deserialization))
	router.POST("/upload", wrap(upload))
	return router
}

func wrap(handler http.HandlerFunc) bunrouter.HandlerFunc {
	return func(w http.ResponseWriter, req bunrouter.Request) error {
		handler(w, req.Request)
		return nil
	}
}

func main() {
	server := &http.Server{Addr: ":3000", Handler: routes(), ErrorLog: log.New(io.Discard, "", 0)}
	_ = server.ListenAndServe()
}
