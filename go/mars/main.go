//go:generate go run github.com/roblillack/mars/cmd/mars-gen register-controllers .

package main

import (
    "net/http"
    "strings"
    "encoding/json"
    "github.com/roblillack/mars"
)

type App struct { *mars.Controller }

func (a App) handle(method, path string) mars.Result {
    req := a.Request.Request
    id := ""
    if path == "/user/{id}" { id = strings.TrimPrefix(req.URL.Path, "/user/") }
    out := &resultWriter{headers: make(http.Header)}
    registerRoutes(func(m, p string, h http.HandlerFunc) {
        if m == method && p == path { fromHTTP(h, out, req, id) }
    })
    if out.status != 0 { a.Response.Status = out.status }
    if out.headers.Get("Content-Type") == "application/json" {
        return a.RenderJSON(json.RawMessage(out.body.Bytes()))
    }
    return a.RenderText("")
}
func (a App) Index() mars.Result { return a.handle("GET", "/") }
func (a App) GetUser(id string) mars.Result { return a.handle("GET", "/user/{id}") }
func (a App) PostUser() mars.Result { return a.handle("POST", "/user") }
func (a App) Serialization() mars.Result { return a.handle("GET", "/serialization") }
func (a App) Deserialization() mars.Result { return a.handle("POST", "/deserialization") }
func (a App) Upload() mars.Result { return a.handle("POST", "/upload") }

func main() {
    RegisterControllers()
    mars.HttpAddr = ":3000"
    mars.RoutesFile = "routes.conf"
    mars.DisableCSRF = true
    mars.SetupRouter()
    mars.Run()
}
