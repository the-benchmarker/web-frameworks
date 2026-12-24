package routes

import (
    "github.com/goravel/framework/facades"
    "goravel/app/http/controllers"
)

func Api() {
    c := controllers.NewApiController()
    facades.Route().Get("/", c.Handle)
    facades.Route().Get("/user/{id}", c.Handle)
    facades.Route().Post("/user", c.Handle)
    facades.Route().Get("/serialization", c.Handle)
    facades.Route().Post("/deserialization", c.Handle)
    facades.Route().Post("/upload", c.Handle)
}
