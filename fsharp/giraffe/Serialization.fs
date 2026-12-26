module Serialization

open Microsoft.AspNetCore.Http
open Giraffe
open Helpers

// GET /serialization?seed=< eight lowercase ASCII letters >
// Only a single query parameter named exactly "seed" is accepted. ASP.NET Core
// query collections are case-insensitive, so the keys are enumerated with a
// case-sensitive comparison to reject e.g. ?Seed=... like the reference does.
let handler : HttpHandler =
    fun (_next : HttpFunc) (ctx : HttpContext) -> task {
        let query = ctx.Request.Query
        let seeds =
            query
            |> Seq.filter (fun kv -> kv.Key = "seed")
            |> Seq.toList
        if query.Count = 1 && seeds.Length = 1 then
            let seed = seeds.[0].Value.ToString()
            if isValidSeed seed then
                let items = Array.init 100 (fun _ -> {| seed = seed |})
                return! respondJson ctx items
            else
                return! respondStatus ctx 400
        else
            return! respondStatus ctx 400
    }
