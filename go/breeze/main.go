package main

import (
    "net/http"
    "runtime"
    "github.com/nelthaarion/breeze/v2"
    "github.com/nelthaarion/breeze/v2/gnetcfg"
)

func main() {
    router := breeze.NewRouter()
    registerRoutes(func(method, path string, handler http.HandlerFunc) {
        h := func(ctx *breeze.Context) error {
            uri := ctx.Req.Path
            if len(ctx.Req.Query) > 0 { uri += "?" + ctx.Req.Query.Encode() }
            headers := make(http.Header)
            for k, v := range ctx.Req.Header { headers.Add(k, v) }
            id := ""
            if path == "/user/{id}" { id = ctx.GetParam("id") }
            out := collect(handler, method, uri, id, headers, ctx.Req.Body)
            ctx.Status(out.status)
            ctx.Res.Body = out.body.Bytes()
            for k, values := range out.headers { for _, v := range values { ctx.SetHeader(k, v) } }
            return nil
        }
        if method == "GET" { router.Handle(breeze.GET, routePath(path), h) } else { router.Handle(breeze.POST, routePath(path), h) }
    })
    app := breeze.New(router, breeze.NewEventLoopWorkerPool(runtime.NumCPU()))
    app.SetPollYield(breeze.PollYieldNever)
    app.SetZeroCopyHeaders(true)
    app.SetEngineConfig(gnetcfg.Config{ReusePort: true})
    app.Run(3000, true)
}
