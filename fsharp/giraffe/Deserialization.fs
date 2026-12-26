module Deserialization

open System.IO
open Microsoft.AspNetCore.Http
open Giraffe
open Helpers

// POST /deserialization — parse exactly 100 items and sum their integral
// numeric IDs from the supplied body.
let handler : HttpHandler =
    fun (_next : HttpFunc) (ctx : HttpContext) -> task {
        let contentType = ctx.Request.ContentType
        if not (isJsonMediaType contentType) then
            return! respondStatus ctx 415
        elif ctx.Request.Query.Count > 0 then
            return! respondStatus ctx 400
        else
            use ms = new MemoryStream()
            do! ctx.Request.Body.CopyToAsync(ms)
            match computeChecksum (ms.ToArray()) with
            | Some sum ->
                return! respondJson ctx {| count = 100; checksum = sum |}
            | None ->
                return! respondStatus ctx 400
    }
