package main

import (
	"io"
	"log/slog"

	"github.com/labstack/echo/v5"
)

func main() {
	e := echo.New()
	e.Logger = slog.New(slog.NewTextHandler(io.Discard, nil))
	e.GET("/", func(*echo.Context) error { return nil })
	e.POST("/user", func(*echo.Context) error { return nil })
	e.GET("/user/:id", user)
	e.GET("/serialization", serialization)
	e.POST("/deserialization", deserialization)
	e.POST("/upload", upload)
	_ = e.Start(":3000")
}
