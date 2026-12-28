package main

import (
	"net/http"

	"github.com/cnotch/apirouter"
)

func main() {
	router := apirouter.New(
		apirouter.API("GET", "/", empty),
		apirouter.API("POST", "/user", empty),
		apirouter.API("GET", "/user/:id", user),
		apirouter.API("GET", "/serialization", serialization),
		apirouter.API("POST", "/deserialization", deserialization),
		apirouter.API("POST", "/upload", upload),
	)
	_ = http.ListenAndServe(":3000", router)
}

func empty(http.ResponseWriter, *http.Request, apirouter.Params) {}

func user(w http.ResponseWriter, r *http.Request, params apirouter.Params) {
	id, err := pathParameter(r, params.ByName("id"))
	if err != nil || !digits(id) {
		badRequest(w)
		return
	}
	writeJSON(w, map[string]string{"id": id})
}
