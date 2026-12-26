module Helpers

open System
open System.Buffers
open System.IO
open System.Security.Cryptography
open System.Text.Json
open System.Threading.Tasks
open Microsoft.AspNetCore.Http

let isValidId (id: string) =
    id.Length = 8 && id |> Seq.forall Char.IsAsciiDigit

let isValidSeed (seed: string) =
    seed.Length = 8 && seed |> Seq.forall Char.IsAsciiLetterLower

let isJsonMediaType (contentType: string) =
    if isNull contentType then false
    else
        let mediaType = contentType.Split(';').[0].Trim().ToLowerInvariant()
        mediaType = "application/json"
        || mediaType.EndsWith("+json")
        || mediaType = "text/x-json"
        || mediaType = "application/jsonrequest"

let computeChecksum (body: byte[]) =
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

let describeUpload (path: string) =
    use file = File.OpenRead path
    use hash = IncrementalHash.CreateHash(HashAlgorithmName.SHA256)
    let buffer = ArrayPool<byte>.Shared.Rent(65536)
    try
        let mutable first = Nullable<byte>()
        let mutable last = Nullable<byte>()
        let mutable offset = 0L
        // RandomAccess.Read needs a SafeFileHandle, not a FileStream.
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

let extractBoundary (contentType: string) =
    contentType.Split(';')
    |> Seq.skip 1
    |> Seq.tryPick (fun parameter ->
        let parameter = parameter.Trim()
        if parameter.StartsWith("boundary=", StringComparison.OrdinalIgnoreCase) then
            Some (parameter.Substring("boundary=".Length).Trim().Trim('"'))
        else
            None)
    |> Option.defaultValue ""

let isValidBoundary (boundary: string) =
    // RFC 2046 section 5.1.1: bchars = DIGIT / ALPHA / "'" / "(" / ")" / "+" / "_" /
    // "," / "-" / "." / "/" / ":" / "=" / "?" / SPACE (space not allowed last).
    not (String.IsNullOrEmpty boundary)
    && not (boundary.EndsWith(" "))
    && boundary
       |> Seq.forall (fun c -> Char.IsAsciiLetterOrDigit c || "'()+_,-./:=? ".Contains c)

// ---------------------------------
// Response helpers
// ---------------------------------

/// Writes a JSON response (System.Text.Json, matching the reference
/// implementation's output shape) and marks the request as handled.
let respondJson (ctx: HttpContext) (data: 'T) : Task<HttpContext option> = task {
    let json = JsonSerializer.Serialize(data)
    ctx.Response.ContentType <- "application/json"
    do! ctx.Response.WriteAsync(json)
    return Some ctx
}

/// Ends the request with the given status code and an empty body.
let respondStatus (ctx: HttpContext) (statusCode: int) : Task<HttpContext option> =
    ctx.Response.StatusCode <- statusCode
    Task.FromResult(Some ctx)
