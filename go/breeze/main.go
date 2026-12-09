package main

import (
	"runtime"
	"runtime/debug"
	"github.com/nelthaarion/breeze/v2"
)

func main() {
	debug.SetGCPercent(800)
	router := breeze.NewRouter()
	
	router.Handle(breeze.GET, "/", func(ctx *breeze.Context) error {
		return ctx.WriteString("")
	})
	router.Handle(breeze.GET, "/user/", func(ctx *breeze.Context) error {
		return ctx.WriteString("")
	})
	router.Handle(breeze.GET, "/user/:id", func(ctx *breeze.Context) error {
		return ctx.WriteString(ctx.GetParam("id"))
	})
	router.Handle(breeze.POST, "/user/", func(ctx *breeze.Context) error {
		return ctx.WriteString("")
	})
	router.Handle(breeze.POST, "/user/:id", func(ctx *breeze.Context) error {
		return ctx.WriteString(ctx.GetParam("id"))
	})

	app := breeze.New(router, breeze.NewEventLoopWorkerPool(runtime.NumCPU()))
	app.SetPollYield(breeze.PollYieldNever)
	app.SetZeroCopyHeaders(true)
	app.Run(3000, true)

}
