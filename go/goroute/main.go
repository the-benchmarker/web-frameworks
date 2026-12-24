package main

import (
 "net/http"
 "strings"
"github.com/goroute/route"
 "log"
 "io"
)

func main() {
 app := route.NewServeMux()
 registerRoutes(func(method, path string, handler http.HandlerFunc) {
  path = strings.ReplaceAll(path, "{id}", ":id")
  h := func(c route.Context) error { r:=c.Request(); r.SetPathValue("id",c.Param("id")); handler(c.Response(),r); return nil }
  if method == "GET" { app.GET(path,h) } else { app.POST(path,h) }
 })
 _ = (&http.Server{Addr:":3000",Handler:app,ErrorLog:log.New(io.Discard,"",0)}).ListenAndServe()
}
