open Frank.Builder
open Microsoft.AspNetCore.Hosting
open Microsoft.Extensions.Logging

let args = System.Environment.GetCommandLineArgs()
webHost args {
    configure (fun b -> b.UseKestrel(fun c -> c.AddServerHeader <- false).ConfigureLogging(fun l -> l.ClearProviders() |> ignore))
    resource (resource "/" { get Contract.empty })
    resource (resource "/user/{id}" { get Contract.user })
    resource (resource "/user" { post Contract.empty })
    resource (resource "/serialization" { get Contract.serialize })
    resource (resource "/deserialization" { post Contract.deserialize })
    resource (resource "/upload" { post Contract.upload })
}
