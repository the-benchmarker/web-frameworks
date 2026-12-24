package main

import (
    "log"
    "net/http"
    "strings"
    "github.com/gofiber/fiber/v3"
)

func main() {
    app := fiber.New(fiber.Config{CaseSensitive: true, StrictRouting: true, DisableHeaderNormalizing: true})
    registerRoutes(func(method, path string, handler http.HandlerFunc) {
        fast := fastBridge(handler, path == "/user/{id}")
        h := func(c fiber.Ctx) error { fast(c.RequestCtx()); return nil }
        path = strings.ReplaceAll(path, "{id}", ":id")
        if method == "GET" { app.Get(path, h) } else { app.Post(path, h) }
    })
    log.Fatal(app.Listen(":3000", fiber.ListenConfig{DisableStartupMessage: true}))
}
