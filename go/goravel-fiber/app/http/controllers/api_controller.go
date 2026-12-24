package controllers

import (
    "github.com/goravel/framework/contracts/http" 
)

type ApiController struct{}
func NewApiController() *ApiController { return &ApiController{} }
func (*ApiController) Handle(ctx http.Context) http.Response {
    req := ctx.Request().Origin()
    out := &writer{headers: make(stdhttp.Header)}
    dispatch(out, req, ctx.Request().Route("id"))
    contentType := out.headers.Get("Content-Type")
    if contentType == "" { contentType = "text/plain" }
    if out.status == 0 { out.status = 200 }
    return ctx.Response().Data(out.status, contentType, out.body.Bytes())
}
