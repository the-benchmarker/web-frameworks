module Program

open System
open System.Buffers
open System.IO
open System.Security.Cryptography
open System.Text.Json
open System.Threading.Tasks
open Falco
open Falco.Routing
open Microsoft.AspNetCore.Builder
open Microsoft.AspNetCore.Http
open Microsoft.AspNetCore.WebUtilities
open Microsoft.Extensions.Logging
open Microsoft.Net.Http.Headers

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
        let mutable count = RandomAccess.Read(file.SafeFileHandle, buffer.AsSpan(), offset)
        while count > 0 do
            if offset = 0L then first <- Nullable(buffer.[0])
            last <- Nullable(buffer.[count - 1])
            hash.AppendData(buffer, 0, count)
            offset <- offset + int64 count
            count <- RandomAccess.Read(file.SafeFileHandle, buffer.AsSpan(), offset)
        {| first_byte = first
           last_byte = last
           checksum = Convert.ToHexStringLower(hash.GetHashAndReset()) |}
    finally
        ArrayPool<byte>.Shared.Return(buffer)

let private extractBoundary (contentType: string) =
    contentType.Split(';')
    |> Seq.skip 1
    |> Seq.tryPick (fun parameter ->
        let parameter = parameter.Trim()
        if parameter.StartsWith("boundary=", StringComparison.OrdinalIgnoreCase) then
            Some (parameter.Substring("boundary=".Length).Trim().Trim('"'))
        else
            None)
    |> Option.defaultValue ""

let private isValidBoundary (boundary: string) =
    // RFC 2046 section 5.1.1: bchars = DIGIT / ALPHA / "'" / "(" / ")" / "+" / "_" /
    // "," / "-" / "." / "/" / ":" / "=" / "?" / SPACE (space not allowed last).
    not (String.IsNullOrEmpty boundary)
    && not (boundary.EndsWith(" "))
    && boundary
       |> Seq.forall (fun c -> Char.IsAsciiLetterOrDigit c || "'()+_,-./:=? ".Contains c)

let private handleUpload (ctx: HttpContext) (contentType: string) = task {
    let boundary = extractBoundary contentType
    if not (isValidBoundary boundary) then
        ctx.Response.StatusCode <- 400
    else
        try
            // Parse sections directly: ReadFormAsync cannot distinguish a part with
            // filename="" (unselected, ignored) from a text part without filename
            // (rejected), since both surface as form values.
            let reader = MultipartReader(boundary, ctx.Request.Body)
            let mutable candidates: string list = []
            let mutable hasTextFilePart = false
            let mutable reading = true
            while reading do
                let! section = reader.ReadNextSectionAsync()
                match section with
                | null ->
                    reading <- false
                | section ->
                    let disposition =
                        ContentDispositionHeaderValue.Parse(section.Headers["Content-Disposition"].ToString())
                    if disposition.Name.Value = "file" then
                        if disposition.FileName.HasValue then
                            if not (String.IsNullOrEmpty disposition.FileName.Value) then
                                let tempPath = Path.GetTempFileName()
                                let fileStream = File.Create(tempPath)
                                do! section.Body.CopyToAsync(fileStream)
                                fileStream.Dispose()
                                candidates <- tempPath :: candidates
                            else
                                do! section.Body.CopyToAsync(Stream.Null)
                        else
                            hasTextFilePart <- true
                            do! section.Body.CopyToAsync(Stream.Null)
                    else
                        do! section.Body.CopyToAsync(Stream.Null)
            match candidates with
            | [ tempPath ] when not hasTextFilePart ->
                try
                    let result = describeUpload tempPath
                    let json = JsonSerializer.Serialize(result)
                    ctx.Response.ContentType <- "application/json"
                    do! ctx.Response.WriteAsync(json)
                finally
                    File.Delete(tempPath)
            | _ ->
                candidates |> List.iter (fun path -> File.Delete path)
                ctx.Response.StatusCode <- 400
        with _ ->
            ctx.Response.StatusCode <- 400
}

// ---------------------------------
// Main
// ---------------------------------

[<EntryPoint>]
let main args =
    let builder = WebApplication.CreateBuilder(args)
    builder.Logging.ClearProviders() |> ignore

    let app = builder.Build()

    app.UseRouting()
        .UseFalco([
            get "/" Response.ofEmpty
            post "/user" Response.ofEmpty
        ])
        .Use(Func<HttpContext, RequestDelegate, Task>(fun ctx next ->
            task {
                let path = ctx.Request.Path.Value
                let method = ctx.Request.Method
                match method, path with
                | "GET", p when p.StartsWith("/user/") ->
                    let id = p.Substring("/user/".Length)
                    if isValidId id then
                        let json = JsonSerializer.Serialize({| id = id |})
                        ctx.Response.ContentType <- "application/json"
                        do! ctx.Response.WriteAsync(json)
                    else
                        ctx.Response.StatusCode <- 400
                | "GET", "/serialization" ->
                    let query = ctx.Request.Query
                    let seeds =
                        query
                        |> Seq.filter (fun kv -> kv.Key = "seed")
                        |> Seq.toList
                    if query.Count = 1 && seeds.Length = 1 then
                        let seed = seeds.[0].Value.ToString()
                        if isValidSeed seed then
                            let items = Array.init 100 (fun _ -> {| seed = seed |})
                            let json = JsonSerializer.Serialize(items)
                            ctx.Response.ContentType <- "application/json"
                            do! ctx.Response.WriteAsync(json)
                        else
                            ctx.Response.StatusCode <- 400
                    else
                        ctx.Response.StatusCode <- 400
                | "POST", "/deserialization" ->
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
                | "POST", "/upload" ->
                    let contentType = ctx.Request.ContentType
                    if isNull contentType || not (contentType.StartsWith("multipart/form-data")) then
                        ctx.Response.StatusCode <- 415
                    else
                        do! handleUpload ctx contentType
                | _ ->
                    do! next.Invoke(ctx)
            } :> Task)) |> ignore

    app.Run()
    0
