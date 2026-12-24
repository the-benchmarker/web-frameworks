open Microsoft.AspNetCore.Builder
open Microsoft.AspNetCore.Hosting
open Microsoft.Extensions.Logging
open Microsoft.AspNetCore.Http
open System.Threading.Tasks

let builder = WebApplication.CreateBuilder(System.Environment.GetCommandLineArgs())
builder.WebHost.ConfigureKestrel(fun c -> c.AddServerHeader <- false) |> ignore
builder.Logging.ClearProviders() |> ignore

open Giraffe
open Giraffe.EndpointRouting
open Microsoft.Extensions.DependencyInjection

builder.Services.AddRouting() |> ignore
let handle (f: HttpContext -> Task) : HttpHandler =
    fun _ ctx -> task {
        do! f ctx
        return Some ctx
    }
let routes = [
    GET [ route "/" (handle Contract.empty)
          route "/user/{id}" (handle Contract.user)
          route "/serialization" (handle Contract.serialize) ]
    POST [ route "/user" (handle Contract.empty)
           route "/deserialization" (handle Contract.deserialize)
           route "/upload" (handle Contract.upload) ]
]
let app = builder.Build()
app.UseRouting() |> ignore
app.UseEndpoints(fun e -> e.MapGiraffeEndpoints(routes)) |> ignore
app.Run()
