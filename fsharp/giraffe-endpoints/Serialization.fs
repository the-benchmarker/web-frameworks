module Serialization

open System.Text.Json
open System.Threading.Tasks
open Microsoft.AspNetCore.Http
open Giraffe
open Helpers

// GET /serialization?seed=<eight lowercase ASCII letters>
let private handle (ctx: HttpContext) = task {
    let query = ctx.Request.Query
    // Query key checks must be ordinal (case-sensitive): ASP.NET Core query
    // collections look keys up case-insensitively, so ?Seed=... must not match.
    let seeds =
        query
        |> Seq.filter (fun kv -> kv.Key = "seed")
        |> Seq.toList
    if query.Count = 1 && seeds.Length = 1 then
        let seed = seeds.[0].Value.ToString()
        if isValidSeed seed then
            let items = Array.init 100 (fun _ -> {| seed = seed |})
            let json = JsonSerializer.Serialize(items)
            ctx.Response.ContentType <- "application/json"
            do! ctx.Response.WriteAsync(json)
        else
            ctx.Response.StatusCode <- 400
    else
        ctx.Response.StatusCode <- 400
}

let handler : HttpHandler = toHttpHandler handle
