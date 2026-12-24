open Microsoft.AspNetCore.Builder
open Microsoft.AspNetCore.Hosting
open Microsoft.Extensions.Logging
open Microsoft.AspNetCore.Http
open System.Threading.Tasks

let builder = WebApplication.CreateBuilder(System.Environment.GetCommandLineArgs())
builder.WebHost.ConfigureKestrel(fun c -> c.AddServerHeader <- false) |> ignore
builder.Logging.ClearProviders() |> ignore

open Oxpecker
open Microsoft.Extensions.DependencyInjection

builder.Services.AddRouting().AddOxpecker() |> ignore
let routes = [
    GET [ route "/" Contract.empty
          route "/user/{id}" Contract.user
          route "/serialization" Contract.serialize ]
    POST [ route "/user" Contract.empty
           route "/deserialization" Contract.deserialize
           route "/upload" Contract.upload ]
]
let app = builder.Build()
app.UseRouting().UseOxpecker(routes) |> ignore
app.Run()
