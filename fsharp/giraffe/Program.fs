module Program

open Microsoft.AspNetCore.Builder
open Microsoft.AspNetCore.Hosting
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.Logging
open Giraffe
open Helpers

// ---------------------------------
// Routing
// ---------------------------------

// GET /user/< eight ASCII digits >
let private userIdHandler (id: string) : HttpHandler =
    fun (_next : HttpFunc) (ctx : HttpContext) -> task {
        if isValidId id then
            return! respondJson ctx {| id = id |}
        else
            return! respondStatus ctx 400
    }

let webApp : HttpHandler =
    choose [
        route "/" >=> GET >=> text ""
        route "/user" >=> POST >=> text ""
        routef "/user/%s" (fun id -> GET >=> userIdHandler id)
        route "/serialization" >=> GET >=> Serialization.handler
        route "/deserialization" >=> POST >=> Deserialization.handler
        route "/upload" >=> POST >=> Upload.handler
        setStatusCode 404 >=> text "Not Found"
    ]

// ---------------------------------
// Entry point
// ---------------------------------

[<EntryPoint>]
let main args =
    let builder = WebApplication.CreateBuilder(args)
    builder.Logging.ClearProviders() |> ignore
    builder.WebHost.ConfigureKestrel(fun options -> options.AddServerHeader <- false) |> ignore
    builder.Services.AddGiraffe() |> ignore

    let app = builder.Build()
    app.UseGiraffe(webApp)

    app.Run()
    0
