module Main

open Microsoft.AspNetCore
open Microsoft.AspNetCore.Builder
open Microsoft.AspNetCore.Hosting
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.DependencyInjection
open Microsoft.Extensions.Hosting
open Microsoft.Extensions.Logging
open WebSharper
open WebSharper.Sitelets
open WebSharper.AspNetCore

type EndPoint =
    | [<EndPoint "/">] Home
    | [<EndPoint "POST /user">] User
    | [<EndPoint "GET /user">] GetUser of id: string
    | [<EndPoint "GET /serialization">] Serialization
    | [<EndPoint "POST /deserialization">] Deserialization
    | [<EndPoint "POST /upload">] Upload

module Site =
    let Main =
        Application.MultiPage(fun (ctx: Context<EndPoint>) (endpoint: EndPoint) ->
            match endpoint with
            | Home ->
                Helpers.emptyContent ()
            | User ->
                Helpers.emptyContent ()
            | GetUser id ->
                if Helpers.isValidId id then
                    Helpers.jsonContent ctx {| id = id |}
                else
                    Helpers.errorContent 400
            | Serialization ->
                Serialization.handle ctx
            | Deserialization ->
                Deserialization.handle ctx
            | Upload ->
                Upload.handle ctx
        )

type Startup() =
    member _.ConfigureServices(services: IServiceCollection) =
        services.AddWebSharperServices() |> ignore
        services.AddLogging(fun b -> b.ClearProviders() |> ignore) |> ignore

    member _.Configure(app: IApplicationBuilder) =
        app.UseWebSharper(fun ws -> ws.Sitelet(Site.Main) |> ignore)
            .Run(fun (context: HttpContext) ->
                context.Response.StatusCode <- 404
                context.Response.WriteAsync("Page not found"))
        |> ignore

[<EntryPoint>]
let main args =
    WebHost.CreateDefaultBuilder(args)
        .UseStartup<Startup>()
        .Build()
        .Run()
    0
