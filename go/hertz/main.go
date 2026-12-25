package main

import (
	"context"
	"io"

	"github.com/cloudwego/hertz/pkg/app"
	"github.com/cloudwego/hertz/pkg/app/server"
	"github.com/cloudwego/hertz/pkg/common/hlog"
)

func main() {
	hlog.SetOutput(io.Discard)
	r := server.New(server.WithHostPorts(":3000"), server.WithDisableHeaderNamesNormalizing(true), server.WithDisablePrintRoute(true))
	r.GET("/", empty)
	r.POST("/user", empty)
	r.GET("/user/:id", user)
	r.GET("/serialization", serialization)
	r.POST("/deserialization", deserialization)
	r.POST("/upload", upload)
	r.Spin()
}

func empty(context.Context, *app.RequestContext) {}
