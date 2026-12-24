open Microsoft.AspNetCore.Builder
open Microsoft.AspNetCore.Hosting
open Microsoft.Extensions.Logging
open Microsoft.AspNetCore.Http
open System.Threading.Tasks

let builder = WebApplication.CreateBuilder(System.Environment.GetCommandLineArgs())
builder.WebHost.ConfigureKestrel(fun c -> c.AddServerHeader <- false) |> ignore
builder.Logging.ClearProviders() |> ignore

open Giraffe

let handle (f: HttpContext -> Task) : HttpHandler =
    fun _ ctx -> task {
        do! f ctx
        return Some ctx
    }

let routes =
    choose [
        GET >=> route "/" >=> handle Contract.empty
        GET >=> routef "/user/%s" (fun id ->
            handle (fun ctx ->
                ctx.Request.RouteValues["id"] <- box id
                Contract.user ctx))
        POST >=> route "/user" >=> handle Contract.empty
        GET >=> route "/serialization" >=> handle Contract.serialize
        POST >=> route "/deserialization" >=> handle Contract.deserialize
        POST >=> route "/upload" >=> handle Contract.upload
    ]
let app = builder.Build()
app.UseGiraffe(routes)
app.Run()
