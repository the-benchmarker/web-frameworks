open System
open System.Buffers
open System.IO
open System.Security.Cryptography
open System.Text.Json
open System.Threading.Tasks
open Microsoft.AspNetCore.Builder
open Microsoft.AspNetCore.Hosting
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.DependencyInjection
open Microsoft.Extensions.Hosting
open Microsoft.Extensions.Logging
open Giraffe
open Giraffe.EndpointRouting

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

let private computeChecksum (body: byte[]) =
    try
        use doc = JsonDocument.Parse(ReadOnlyMemory body)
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

let private describeUpload (path: string) =
    use file = File.OpenRead path
    use hash = IncrementalHash.CreateHash(HashAlgorithmName.SHA256)
    let buffer = ArrayPool<byte>.Shared.Rent(65536)
    try
        let mutable first = Nullable<byte>()
        let mutable last = Nullable<byte>()
        let mutable offset = 0L
        let mutable count = RandomAccess.Read(file, buffer.AsSpan(), offset)
        while count > 0 do
            if offset = 0L then first <- Nullable(buffer.[0])
            last <- Nullable(buffer.[count - 1])
            hash.AppendData(buffer, 0, count)
            offset <- offset + int64 count
            count <- RandomAccess.Read(file, buffer.AsSpan(), offset)
        {| first_byte = first
           last_byte = last
           checksum = Convert.ToHexStringLower(hash.GetHashAndReset()) |}
    finally
        ArrayPool<byte>.Shared.Return(buffer)

// ---------------------------------
// Web app
// ---------------------------------

let webApp =
    [ GET [
        route "/" (text "")
        routef "/user/%s" (fun id ->
            if isValidId id then
                json {| id = id |}
            else
                setStatusCode 400 >=> text "")
        route "/serialization" (warbler (fun ctx ->
            let query = ctx.Request.Query
            if query.Count = 1 && query.ContainsKey("seed") then
                let seed = query.["seed"].ToString()
                if isValidSeed seed then
                    let items = Array.init 100 (fun _ -> {| seed = seed |})
                    json items
                else
                    setStatusCode 400 >=> text ""
            else
                setStatusCode 400 >=> text ""))
      ]
      POST [
        route "/user" (text "")
        route "/deserialization" (warbler (fun ctx ->
            let contentType = ctx.Request.ContentType
            if not (isJsonMediaType contentType) then
                setStatusCode 415 >=> text ""
            elif ctx.Request.Query.Count > 0 then
                setStatusCode 400 >=> text ""
            else
                task {
                    use reader = new StreamReader(ctx.Request.Body)
                    let! body = reader.ReadToEndAsync()
                    let bytes = Text.Encoding.UTF8.GetBytes(body)
                    match computeChecksum bytes with
                    | Some sum -> return! json {| count = 100; checksum = sum |} ctx
                    | None -> return! setStatusCode 400 >=> text "" ctx
                }))
        route "/upload" (warbler (fun ctx ->
            let contentType = ctx.Request.ContentType
            if isNull contentType || not (contentType.StartsWith("multipart/form-data")) then
                setStatusCode 415 >=> text ""
            else
                task {
                    let! form = ctx.Request.ReadFormAsync()
                    let fileParts =
                        form.Files
                        |> Seq.filter (fun f -> f.Name = "file" && f.FileName <> "")
                        |> Seq.toList
                    match fileParts with
                    | [ file ] ->
                        use stream = file.OpenReadStream()
                        use ms = new MemoryStream()
                        do! stream.CopyToAsync(ms)
                        let tempPath = Path.GetTempFileName()
                        try
                            File.WriteAllBytes(tempPath, ms.ToArray())
                            return! json (describeUpload tempPath) ctx
                        finally
                            File.Delete(tempPath)
                    | _ -> return! setStatusCode 400 >=> text "" ctx
                }))
      ] ]

// ---------------------------------
// Config and Main
// ---------------------------------

let configureApp (app: IApplicationBuilder) =
    app
        .UseRouting()
        .UseEndpoints(fun e -> e.MapGiraffeEndpoints(webApp))
    |> ignore

let configureLogging (log: ILoggingBuilder) =
    log.ClearProviders()
    |> ignore

let configureServices (services: IServiceCollection) = services.AddRouting() |> ignore

let args = System.Environment.GetCommandLineArgs()

Host
    .CreateDefaultBuilder(args)
    .ConfigureWebHost(fun webHost ->
        webHost
            .UseKestrel(fun c -> c.AddServerHeader <- false)
            .ConfigureLogging(configureLogging)
            .ConfigureServices(configureServices)
            .Configure(configureApp)
        |> ignore)
    .Build()
    .Run()
