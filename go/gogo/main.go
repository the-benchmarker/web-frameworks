package main

import (
	"runtime"

	gogo "github.com/Snocko-main/gogo"
)

func main() {
	runtime.LockOSThread()
	defer runtime.UnlockOSThread()
	app, err := gogo.NewApp()
	if err != nil {
		return
	}
	defer app.Close()
	app.Get("/", empty)
	app.Post("/user", empty)
	app.Get("/user/:id", user)
	app.Get("/serialization", serialization)
	app.Post("/deserialization", deserialization)
	app.Post("/upload", upload)
	if !app.Listen(3000) {
		return
	}
	app.Run()
}

func empty(res *gogo.Response, _ *gogo.Request) { res.Send(200, "", "") }
