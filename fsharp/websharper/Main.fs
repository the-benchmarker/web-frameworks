open Microsoft.AspNetCore.Builder
open Microsoft.AspNetCore.Hosting
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.DependencyInjection
open Microsoft.Extensions.Hosting
open Microsoft.Extensions.Logging
open System.IO
open WebSharper
open WebSharper.AspNetCore
open WebSharper.Sitelets

type EndPoint =
    | [<EndPoint "GET /">] Home
    | [<EndPoint "GET /user">] User of id: string
    | [<EndPoint "POST /user">] CreateUser
    | [<EndPoint "GET /serialization">] Serialize
    | [<EndPoint "POST /deserialization">] Deserialize
    | [<EndPoint "POST /upload">] Upload

module Site =
    let Main =
        Application.MultiPage(fun context endpoint ->
            let original = context.Environment["WebSharper.AspNetCore.HttpContext"] :?> HttpContext
            let ctx = DefaultHttpContext()
            ctx.RequestServices <- original.RequestServices
            ctx.Request.Body <- original.Request.Body
            ctx.Request.ContentType <- original.Request.ContentType
            ctx.Request.QueryString <- original.Request.QueryString
            use output = new MemoryStream()
            ctx.Response.Body <- output
            match endpoint with
            | Home | CreateUser -> ()
            | User id ->
                ctx.Request.RouteValues["id"] <- box id
                (Contract.user ctx).GetAwaiter().GetResult()
            | Serialize -> (Contract.serialize ctx).GetAwaiter().GetResult()
            | Deserialize -> (Contract.deserialize ctx).GetAwaiter().GetResult()
            | Upload -> (Contract.upload ctx).GetAwaiter().GetResult()
            let bytes = output.ToArray()
            let headers = if ctx.Response.ContentType = null then [] else [Http.Header.Custom "Content-Type" ctx.Response.ContentType]
            Content.Custom(
                Status = Http.Status.Custom ctx.Response.StatusCode None,
                Headers = headers,
                WriteBody = fun stream -> stream.Write(bytes, 0, bytes.Length)))

type Startup() =
    member _.ConfigureServices(services: IServiceCollection) = services.AddWebSharper() |> ignore
    member _.Configure(app: IApplicationBuilder) =
        app.UseWebSharper(fun builder -> builder.Sitelet(Site.Main) |> ignore).Run(fun context ->
            context.Response.StatusCode <- 404
            context.Response.CompleteAsync())

Host.CreateDefaultBuilder(System.Environment.GetCommandLineArgs())
    .ConfigureWebHost(fun host ->
        host.UseKestrel(fun c -> c.AddServerHeader <- false)
            .ConfigureLogging(fun logging -> logging.ClearProviders() |> ignore)
            .UseStartup<Startup>() |> ignore)
    .Build().Run()
