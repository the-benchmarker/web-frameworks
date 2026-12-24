package main

import (
 "net/http"
 "strings"
"gopkg.in/macaron.v1"
 "log"
)

func main() {
 app := macaron.NewWithLogger(io.Discard)
 registerRoutes(func(method, path string, handler http.HandlerFunc) {
  path = strings.ReplaceAll(path, "{id}", ":id")
  h := func(c *macaron.Context) { r:=c.Req.Request; r.SetPathValue("id",c.Params("id")); handler(c.Resp,r) }
  if method == "GET" { app.Get(path,h) } else { app.Post(path,h) }
 })
 _ = (&http.Server{Addr:":3000",Handler:app,ErrorLog:log.New(io.Discard,"",0)}).ListenAndServe()
}
