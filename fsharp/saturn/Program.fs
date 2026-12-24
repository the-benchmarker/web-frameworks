open Giraffe
open Saturn
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.Logging

let handle (f: HttpContext -> System.Threading.Tasks.Task) : HttpHandler =
    fun _ ctx -> task {
        do! f ctx
        return Some ctx
    }

let routes = router {
    get "/" (handle Contract.empty)
    getf "/user/%s" (fun id -> handle (fun ctx ->
        ctx.Request.RouteValues["id"] <- box id
        Contract.user ctx))
    post "/user" (handle Contract.empty)
    get "/serialization" (handle Contract.serialize)
    post "/deserialization" (handle Contract.deserialize)
    post "/upload" (handle Contract.upload)
}

let app = application {
    url "http://0.0.0.0:3000"
    use_router routes
    logging (fun logger -> logger.ClearProviders() |> ignore)
}

run app
