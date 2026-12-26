module Program

open System
open System.Text.Json
open System.Threading.Tasks
open Microsoft.AspNetCore.Builder
open Microsoft.AspNetCore.Hosting
open Microsoft.AspNetCore.Http
open Microsoft.AspNetCore.Routing
open Microsoft.Extensions.DependencyInjection
open Microsoft.Extensions.Hosting
open Microsoft.Extensions.Logging
open Giraffe
open Giraffe.EndpointRouting
open Helpers

// GET /user/<id> — the id must be eight ASCII digits.
let private handleUser (id: string) (ctx: HttpContext) = task {
    if isValidId id then
        let json = JsonSerializer.Serialize({| id = id |})
        ctx.Response.ContentType <- "application/json"
        do! ctx.Response.WriteAsync(json)
    else
        ctx.Response.StatusCode <- 400
}

let webApp =
    [ GET [
        route "/" (text "")
        routef "/user/%s" (fun (id: string) -> toHttpHandler (handleUser id))
        route "/serialization" Serialization.handler
      ]
      POST [
        route "/user" (text "")
        route "/deserialization" Deserialization.handler
        route "/upload" Upload.handler
      ] ]

let configureApp (app: IApplicationBuilder) =
    app
        .UseRouting()
        .UseEndpoints(fun (endpoints: IEndpointRouteBuilder) -> endpoints.MapGiraffeEndpoints(webApp))
    |> ignore

let configureLogging (log: ILoggingBuilder) =
    log.ClearProviders()
    |> ignore

let configureServices (services: IServiceCollection) =
    services.AddRouting()
    |> ignore

[<EntryPoint>]
let main _ =
    let args = Environment.GetCommandLineArgs()

    Host
        .CreateDefaultBuilder(args)
        .ConfigureWebHost(fun webHost ->
            webHost
                .UseKestrel(fun options -> options.AddServerHeader <- false)
                .ConfigureLogging(configureLogging)
                .ConfigureServices(configureServices)
                .Configure(configureApp)
            |> ignore)
        .Build()
        .Run()
    0
