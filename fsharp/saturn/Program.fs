module Program

open System.Threading.Tasks
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.Logging
open Giraffe.Core
open Giraffe.ResponseWriters
open Saturn
open Helpers

// ---------------------------------
// Routes
// ---------------------------------

let private userIdHandler (id: string) : HttpHandler =
    fun (_next: HttpFunc) (ctx: HttpContext) -> task {
        if isValidId id then
            let json = System.Text.Json.JsonSerializer.Serialize({| id = id |})
            ctx.Response.ContentType <- "application/json"
            do! ctx.Response.WriteAsync(json)
            return Some ctx
        else
            ctx.Response.StatusCode <- 400
            return Some ctx
    }

let topRouter = router {
    get "/" (text "")
    post "/user" (text "")
    getf "/user/%s" userIdHandler
    get "/serialization" Serialization.handler
    post "/deserialization" Deserialization.handler
    post "/upload" Upload.handler

    not_found_handler (setStatusCode 404 >=> text "Not Found")
}

let app = application {
    use_router topRouter
    logging (fun logger -> logger.ClearProviders() |> ignore)
}

// ---------------------------------
// Main
// ---------------------------------

[<EntryPoint>]
let main args =
    run app |> ignore
    0
