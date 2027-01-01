module Program

open System
open System.Text.Json
open System.Threading.Tasks
open Falco
open Falco.Routing
open Microsoft.AspNetCore.Builder
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.Logging
open Helpers

// ---------------------------------
// Main
// ---------------------------------

[<EntryPoint>]
let main args =
    let builder = WebApplication.CreateBuilder(args)
    builder.Logging.ClearProviders() |> ignore

    let app = builder.Build()

    app.UseRouting()
        .UseFalco([
            get "/" Response.ofEmpty
            post "/user" Response.ofEmpty
        ])
        .Use(Func<HttpContext, RequestDelegate, Task>(fun ctx next ->
            task {
                let path = ctx.Request.Path.Value
                let method = ctx.Request.Method
                match method, path with
                | "GET", p when p.StartsWith("/user/") ->
                    let id = p.Substring("/user/".Length)
                    if isValidId id then
                        let json = JsonSerializer.Serialize({| id = id |})
                        ctx.Response.ContentType <- "application/json"
                        do! ctx.Response.WriteAsync(json)
                    else
                        ctx.Response.StatusCode <- 400
                | "GET", "/serialization" ->
                    do! Serialization.handleSerialization ctx
                | "POST", "/deserialization" ->
                    do! Deserialization.handleDeserialization ctx
                | "POST", "/upload" ->
                    let contentType = ctx.Request.ContentType
                    if isNull contentType || not (contentType.StartsWith("multipart/form-data")) then
                        ctx.Response.StatusCode <- 415
                    else
                        do! Upload.handleUpload ctx contentType
                | _ ->
                    do! next.Invoke(ctx)
            } :> Task)) |> ignore

    app.Run()
    0
