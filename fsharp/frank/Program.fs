open System
open System.Buffers
open System.IO
open System.Security.Cryptography
open System.Text.Json
open System.Threading.Tasks
open Frank.Builder
open Microsoft.AspNetCore.Hosting
open Microsoft.AspNetCore.Http
open Microsoft.AspNetCore.Routing
open Microsoft.Extensions.Logging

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
                    do! ctx.Response.WriteAsync(json)
                    ctx.Response.ContentType <- "application/json"
                else
                    ctx.Response.StatusCode <- 400
            })
    }

let serialization =
    resource "/serialization" {
        name "Serialization"
        get (fun (ctx: HttpContext) ->
            task {
                let query = ctx.Request.Query
                if query.Count = 1 && query.ContainsKey("seed") then
                    let seed = query.["seed"].ToString()
                    if isValidSeed seed then
                        let items = Array.init 100 (fun _ -> {| seed = seed |})
                        let json = JsonSerializer.Serialize(items)
                        ctx.Response.ContentType <- "application/json"
                        do! ctx.Response.WriteAsync(json)
                    else
                        ctx.Response.StatusCode <- 400
                else
                    ctx.Response.StatusCode <- 400
            })
    }

let deserialization =
    resource "/deserialization" {
        name "Deserialization"
        post (fun (ctx: HttpContext) ->
            task {
                let contentType = ctx.Request.ContentType
                if not (isJsonMediaType contentType) then
                    ctx.Response.StatusCode <- 415
                elif ctx.Request.Query.Count > 0 then
                    ctx.Response.StatusCode <- 400
                else
                    use reader = new StreamReader(ctx.Request.Body)
                    let! body = reader.ReadToEndAsync()
                    let bytes = Text.Encoding.UTF8.GetBytes(body)
                    match computeChecksum bytes with
                    | Some sum ->
                        let json = JsonSerializer.Serialize({| count = 100; checksum = sum |})
                        ctx.Response.ContentType <- "application/json"
                        do! ctx.Response.WriteAsync(json)
                    | None ->
                        ctx.Response.StatusCode <- 400
            })
    }

let upload =
    resource "/upload" {
        name "Upload"
        post (fun (ctx: HttpContext) ->
            task {
                let contentType = ctx.Request.ContentType
                if isNull contentType || not (contentType.StartsWith("multipart/form-data")) then
                    ctx.Response.StatusCode <- 415
                else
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
                            let result = describeUpload tempPath
                            let json = JsonSerializer.Serialize(result)
                            ctx.Response.ContentType <- "application/json"
                            do! ctx.Response.WriteAsync(json)
                        finally
                            File.Delete(tempPath)
                    | _ ->
                        ctx.Response.StatusCode <- 400
            })
    }

let args = System.Environment.GetCommandLineArgs()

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
