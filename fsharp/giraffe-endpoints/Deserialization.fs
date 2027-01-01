module Deserialization

open System.IO
open System.Text
open System.Text.Json
open System.Threading.Tasks
open Microsoft.AspNetCore.Http
open Giraffe
open Helpers

// POST /deserialization — parse 100 items and sum their integral numeric IDs.
let private handle (ctx: HttpContext) = task {
    let contentType = ctx.Request.ContentType
    if not (isJsonMediaType contentType) then
        ctx.Response.StatusCode <- 415
    elif ctx.Request.Query.Count > 0 then
        ctx.Response.StatusCode <- 400
    else
        use reader = new StreamReader(ctx.Request.Body)
        let! body = reader.ReadToEndAsync()
        let bytes = Encoding.UTF8.GetBytes(body)
        match computeChecksum bytes with
        | Some sum ->
            let json = JsonSerializer.Serialize({| count = 100; checksum = sum |})
            ctx.Response.ContentType <- "application/json"
            do! ctx.Response.WriteAsync(json)
        | None ->
            ctx.Response.StatusCode <- 400
}

let handler : HttpHandler = toHttpHandler handle
