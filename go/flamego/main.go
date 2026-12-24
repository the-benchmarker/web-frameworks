package main

import (
 "net/http"
"github.com/flamego/flamego"
 "io"
)

func main() {
 app := flamego.NewWithLogger(io.Discard)
 registerRoutes(func(method, path string, handler http.HandlerFunc) {
  h := func(c flamego.Context) { r:=c.Request().Request; r.SetPathValue("id",c.Param("id")); handler(c.ResponseWriter(),r) }
  if method == "GET" { app.Get(path,h) } else { app.Post(path,h) }
 })
 app.Run(3000)
}
