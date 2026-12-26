module Program

open System
open System.Text.Json
open System.Threading.Tasks
open Microsoft.AspNetCore.Builder
open Microsoft.AspNetCore.Hosting
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.DependencyInjection
open Microsoft.Extensions.Hosting
open Microsoft.Extensions.Logging
open Oxpecker

// ---------------------------------
// Handlers
// ---------------------------------

let private isValidId (id: string) =
    id.Length = 8 && id |> Seq.forall Char.IsAsciiDigit

let private emptyHandler: HttpContext -> Task = fun _ -> Task.CompletedTask

let private userIdHandler: HttpContext -> Task =
    fun ctx ->
        task {
            // The ID comes from the route, never from the query string.
            let id = ctx.Request.RouteValues["id"] :?> string
            if not (isNull id) && isValidId id then
                let json = JsonSerializer.Serialize({| id = id |})
                ctx.Response.ContentType <- "application/json"
                do! ctx.Response.WriteAsync(json)
            else
                ctx.Response.StatusCode <- 400
        } :> Task

// ---------------------------------
// Routes
// ---------------------------------

// Oxpecker's `route` expects HttpContext -> Task; `task` CEs produce Task<unit>.
let private asHandler (handler: HttpContext -> Task<unit>) : HttpContext -> Task =
    fun ctx -> handler ctx :> Task

let private endpoints = [
    GET [
        route "/" emptyHandler
        route "/user/{id}" userIdHandler
        route "/serialization" (asHandler Serialization.handleSerialization)
    ]
    POST [
        route "/user" emptyHandler
        route "/deserialization" (asHandler Deserialization.handleDeserialization)
        route "/upload" (asHandler Upload.handleUpload)
    ]
]

// ---------------------------------
// Host configuration
// ---------------------------------

let private configureLogging (log: ILoggingBuilder) = log.ClearProviders() |> ignore

let private configureServices (services: IServiceCollection) =
    services.AddRouting().AddOxpecker() |> ignore

let private configureApp (app: IApplicationBuilder) =
    app.UseRouting()
        .UseOxpecker(endpoints)
        .Run(fun ctx ->
            // Terminal middleware: unmatched requests are 404, not 200-empty.
            ctx.Response.StatusCode <- 404
            Task.CompletedTask)
    |> ignore

[<EntryPoint>]
let main args =
    Host
        .CreateDefaultBuilder(args)
        .ConfigureWebHost(fun webHost ->
            webHost
                .UseKestrel(fun c -> c.AddServerHeader <- false)
                .ConfigureLogging(configureLogging)
                .ConfigureServices(configureServices)
                .Configure(configureApp)
            |> ignore)
        .Build()
        .Run()
    0
