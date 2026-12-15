package main

import (
	"io"

	"github.com/labstack/echo/v4"
)

func main() {
	e := echo.New()
	e.HideBanner = true
	e.HidePort = true
	e.Logger.SetOutput(io.Discard)

	e.GET("/", func(c echo.Context) error {
		_, err := c.Response().Write([]byte(""))
		return err
	})

	e.GET("/user/:id", func(c echo.Context) error {
		_, err := c.Response().Write([]byte(c.Param("id")))
		return err
	})

	e.POST("/user", func(c echo.Context) error {
		_, err := c.Response().Write([]byte(""))
		return err
	})

	e.Start(":3000")
}
