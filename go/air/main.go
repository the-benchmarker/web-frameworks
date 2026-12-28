package main

import (
	"io"
	"log"

	"github.com/aofei/air"
)

func main() {
	a := air.Default
	a.ErrorLogger = log.New(io.Discard, "", 0)
	a.Address = ":3000"

	a.GET("/", func(req *air.Request, res *air.Response) error {
		return res.WriteString("")
	})

	a.GET("/user/:id", func(req *air.Request, res *air.Response) error {
		return serveUser(req, res)
	})

	a.POST("/user", func(req *air.Request, res *air.Response) error {
		return res.WriteString("")
	})
	a.GET("/serialization", serialization)
	a.POST("/deserialization", deserialization)
	a.POST("/upload", upload)

	a.Serve()
}
