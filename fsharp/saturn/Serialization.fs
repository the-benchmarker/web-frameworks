module Serialization

open System.Text.Json
open Microsoft.AspNetCore.Http
open Giraffe.Core
open Helpers

// GET /serialization handler: seed validation + JSON response.
// Query key checks must be case-sensitive: ASP.NET Core query collections are
// case-insensitive for lookups (ContainsKey/indexer), so we iterate the pairs
// and compare keys ordinally instead. Duplicate keys surface as a single pair
// whose StringValues.ToString() joins the values with commas, which then fails
// seed validation, yielding the required 400.
let handler: HttpHandler =
    fun (_next: HttpFunc) (ctx: HttpContext) -> task {
        let query = ctx.Request.Query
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
                return Some ctx
            else
                ctx.Response.StatusCode <- 400
                return Some ctx
        else
            ctx.Response.StatusCode <- 400
            return Some ctx
    }
