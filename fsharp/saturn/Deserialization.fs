module Deserialization

open System.IO
open System.Text
open System.Text.Json
open Microsoft.AspNetCore.Http
open Giraffe.Core
open Helpers

// POST /deserialization handler: media-type check (415) before anything else,
// then query rejection (400), then body checksum computation.
let handler: HttpHandler =
    fun (_next: HttpFunc) (ctx: HttpContext) -> task {
        let contentType = ctx.Request.ContentType
        if not (isJsonMediaType contentType) then
            ctx.Response.StatusCode <- 415
            return Some ctx
        elif ctx.Request.Query.Count > 0 then
            ctx.Response.StatusCode <- 400
            return Some ctx
        else
            use reader = new StreamReader(ctx.Request.Body)
            let! body = reader.ReadToEndAsync()
            let bytes = Encoding.UTF8.GetBytes(body)
            match computeChecksum bytes with
            | Some sum ->
                let json = JsonSerializer.Serialize({| count = 100; checksum = sum |})
                ctx.Response.ContentType <- "application/json"
                do! ctx.Response.WriteAsync(json)
                return Some ctx
            | None ->
                ctx.Response.StatusCode <- 400
                return Some ctx
    }
