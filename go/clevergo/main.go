package main

import (
 "net/http"
 "strings"
clevergo "clevergo.tech/clevergo"
)

func main() {
 app := clevergo.Pure()
 registerRoutes(func(method, path string, handler http.HandlerFunc) {
  path = strings.ReplaceAll(path, "{id}", ":id")
  h := func(c *clevergo.Context) error { c.Request.SetPathValue("id", c.Params.String("id")); handler(c.Response, c.Request); return nil }
  if method == "GET" { app.Get(path,h) } else { app.Post(path,h) }
 })
 app.Run(":3000")
}
