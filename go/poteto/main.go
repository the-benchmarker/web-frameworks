package main

import "github.com/poteto-go/poteto"

func main() {
	p := poteto.NewWithOption(poteto.PotetoOption{WithRequestId: false, ListenerNetwork: "tcp"})
	p.GET("/", empty)
	p.POST("/user", empty)
	p.GET("/user/:id", user)
	p.GET("/serialization", serialization)
	p.POST("/deserialization", deserialization)
	p.POST("/upload", upload)
	_ = p.Run(":3000")
}

func empty(ctx poteto.Context) error { return ctx.GetResponse().Write(nil) }
