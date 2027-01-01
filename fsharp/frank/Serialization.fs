module Serialization

open System.Text.Json
open Microsoft.AspNetCore.Http
open Helpers

// GET /serialization?seed=<eight lowercase ASCII letters>
let handleSerialization (ctx: HttpContext) = task {
    let query = ctx.Request.Query
    // ASP.NET Core query collections are case-insensitive; compare keys
    // ordinally so that e.g. ?Seed=... is rejected with 400.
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
