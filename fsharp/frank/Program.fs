module Program

open System
open System.Text.Json
open System.Threading.Tasks
open Frank.Builder
open Microsoft.AspNetCore.Hosting
open Microsoft.AspNetCore.Http
open Microsoft.AspNetCore.Routing
open Microsoft.Extensions.Logging
open Helpers

// ---------------------------------
// Resources
// ---------------------------------

let home =
    resource "/" {
        name "Home"
        get (fun _ -> Task.CompletedTask)
    }

let user =
    resource "/user" {
        name "User"
        post (fun _ -> Task.CompletedTask)
    }

let userId =
    resource "/user/{id}" {
        name "User Id"
        get (fun (ctx: HttpContext) ->
            task {
                let id = ctx.GetRouteValue("id") :?> string
                if isValidId id then
                    let json = JsonSerializer.Serialize({| id = id |})
                    ctx.Response.ContentType <- "application/json"
                    do! ctx.Response.WriteAsync(json)
                else
                    ctx.Response.StatusCode <- 400
            })
    }

let serialization =
    resource "/serialization" {
        name "Serialization"
        get (Serialization.handleSerialization)
    }

let deserialization =
    resource "/deserialization" {
        name "Deserialization"
        post (Deserialization.handleDeserialization)
    }

let upload =
    resource "/upload" {
        name "Upload"
        post (Upload.handleUpload)
    }

// ---------------------------------
// Main
// ---------------------------------

[<EntryPoint>]
let main args =
    webHost args {
        configure (fun bldr ->
            bldr.UseKestrel(fun c -> c.AddServerHeader <- false)
                .ConfigureLogging(fun c -> c.ClearProviders() |> ignore))
        resource home
        resource user
        resource userId
        resource serialization
        resource deserialization
        resource upload
    }
    0
