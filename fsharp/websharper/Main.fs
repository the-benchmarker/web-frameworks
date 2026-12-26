open System
open System.IO
open System.Text.Json
open Microsoft.AspNetCore.Builder
open Microsoft.AspNetCore.Hosting
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.DependencyInjection
open Microsoft.Extensions.Hosting
open Microsoft.Extensions.Logging
open WebSharper
open WebSharper.AspNetCore
open WebSharper.Sitelets

// ---------------------------------
// Helpers
// ---------------------------------

let private isValidId (id: string) =
    id.Length = 8 && id |> Seq.forall Char.IsAsciiDigit

let private isValidSeed (seed: string) =
    seed.Length = 8 && seed |> Seq.forall Char.IsAsciiLetterLower

let private isJsonMediaType (contentType: string) =
    if isNull contentType then false
    else
        let mediaType = contentType.Split(';').[0].Trim().ToLowerInvariant()
        mediaType = "application/json"
        || mediaType.EndsWith("+json")
        || mediaType = "text/x-json"
        || mediaType = "application/jsonrequest"

let private computeChecksum (body: string) =
    try
        use doc = JsonDocument.Parse(body)
        let items = doc.RootElement.GetProperty("items").EnumerateArray() |> Seq.toArray
        if items.Length = 100 then
            let ids =
                items
                |> Array.map (fun item ->
                    match item.TryGetProperty("id") with
                    | true, id when id.ValueKind = JsonValueKind.Number ->
                        match id.TryGetDecimal() with
                        | true, n when n >= 0M && n <= 1000000M && Decimal.IsInteger n -> Some (int64 n)
                        | _ -> None
                    | _ -> None)
            if ids |> Array.forall Option.isSome then
                Some (ids |> Array.sumBy Option.get)
            else
                None
        else
            None
    with
    | :? JsonException
    | :? InvalidOperationException
    | :? Collections.Generic.KeyNotFoundException -> None

// ---------------------------------
// Endpoints
// ---------------------------------

type EndPoint =
    | [<EndPoint "GET /">] Home
    | [<EndPoint "GET /user/{id}">] GetUser of id: string
    | [<EndPoint "POST /user">] User
    | [<EndPoint "GET /serialization">] Serialization
    | [<EndPoint "POST /deserialization">] Deserialization
    | [<EndPoint "POST /upload">] Upload

module Site =
    let jsonContent (value: 'T) =
        let json = JsonSerializer.Serialize(value)
        Content.Json json

    let Main =
        Application.MultiPage(fun ctx endpoint ->
            match endpoint with
            | Home -> Content.Ok
            | GetUser id ->
                if isValidId id then
                    Content.Ok \> jsonContent {| id = id |}
                else
                    Content.NotFound
            | User -> Content.Ok
            | Serialization ->
                let query = ctx.Request.Query
                if query.Count = 1 && query.ContainsKey("seed") then
                    let seed = query.["seed"].ToString()
                    if isValidSeed seed then
                        let items = Array.init 100 (fun _ -> {| seed = seed |})
                        Content.Ok \> jsonContent items
                    else
                        Content.BadRequest
                else
                    Content.BadRequest
            | Deserialization ->
                let contentType = ctx.Request.ContentType
                if not (isJsonMediaType contentType) then
                    Content.UnsupportedMediaType
                elif ctx.Request.Query.Count > 0 then
                    Content.BadRequest
                else
                    use reader = new StreamReader(ctx.Request.Body)
                    let body = reader.ReadToEnd()
                    match computeChecksum body with
                    | Some sum -> Content.Ok \> jsonContent {| count = 100; checksum = sum |}
                    | None -> Content.BadRequest
            | Upload ->
                let contentType = ctx.Request.ContentType
                if isNull contentType || not (contentType.StartsWith("multipart/form-data")) then
                    Content.UnsupportedMediaType
                else
                    let form = ctx.Request.ReadForm()
                    let fileParts =
                        form.Files
                        |> Seq.filter (fun f -> f.Name = "file" && f.FileName <> "")
                        |> Seq.toList
                    match fileParts with
                    | [ file ] ->
                        use stream = file.OpenReadStream()
                        use ms = new MemoryStream()
                        stream.CopyTo(ms)
                        let bytes = ms.ToArray()
                        use hash = Security.Cryptography.SHA256.Create()
                        let checksum = hash.ComputeHash(bytes) |> Convert.ToHexStringLower
                        let firstByte = if bytes.Length > 0 then Nullable(bytes.[0]) else Nullable<byte>()
                        let lastByte = if bytes.Length > 0 then Nullable(bytes.[bytes.Length - 1]) else Nullable<byte>()
                        Content.Ok \> jsonContent {| first_byte = firstByte; last_byte = lastByte; checksum = checksum |}
                    | _ -> Content.BadRequest)

type Startup() =

    member this.ConfigureServices(services: IServiceCollection) = services.AddWebSharper() |> ignore

    member this.Configure(app: IApplicationBuilder) =
        app.UseWebSharper(fun builder -> builder.Sitelet(Site.Main) |> ignore).Run(fun context ->
           context.Response.StatusCode <- 404
           context.Response.WriteAsync("Page not found"))

let args = System.Environment.GetCommandLineArgs()

Host.CreateDefaultBuilder(args)
    .ConfigureWebHost(fun webHost ->
        webHost.UseKestrel(fun c -> c.AddServerHeader <- false)
                .ConfigureLogging(fun config -> config.ClearProviders() |> ignore)
                .UseStartup<Startup>()
                |> ignore)
    .Build()
    .Run()
