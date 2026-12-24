open Microsoft.AspNetCore.Builder
open Microsoft.AspNetCore.Hosting
open Microsoft.Extensions.Logging
open Microsoft.AspNetCore.Http
open System.Threading.Tasks

let builder = WebApplication.CreateBuilder(System.Environment.GetCommandLineArgs())
builder.WebHost.ConfigureKestrel(fun c -> c.AddServerHeader <- false) |> ignore
builder.Logging.ClearProviders() |> ignore

open Falco
open Falco.Routing
let app = builder.Build()
app.UseRouting().UseFalco([
    get "/" Contract.empty
    get "/user/{id}" Contract.user
    post "/user" Contract.empty
    get "/serialization" Contract.serialize
    post "/deserialization" Contract.deserialize
    post "/upload" Contract.upload
]) |> ignore
app.Run()
