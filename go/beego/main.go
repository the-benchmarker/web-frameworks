package main

import (
    "io"
    "log"
    "net/http"
    "strings"
    "github.com/beego/beego/v2/core/logs"
    beego "github.com/beego/beego/v2/server/web"
    "github.com/beego/beego/v2/server/web/context"
)

func main() {
    logs.SetLevel(logs.LevelEmergency - 1)
    beego.BConfig.WebConfig.EnableGzip = false
    registerRoutes(func(method, path string, handler http.HandlerFunc) {
        path = strings.ReplaceAll(path, "{id}", ":id")
        h := func(ctx *context.Context) {
            ctx.Request.SetPathValue("id", ctx.Input.Param(":id"))
            handler(ctx.ResponseWriter, ctx.Request)
        }
        if method == "GET" { beego.Get(path, h) } else { beego.Post(path, h) }
    })
    _ = (&http.Server{Addr: ":3000", Handler: beego.BeeApp.Handlers, ErrorLog: log.New(io.Discard, "", 0)}).ListenAndServe()
}
