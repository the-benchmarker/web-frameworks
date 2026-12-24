open System
open System.Buffers
open System.IO
open System.Security.Cryptography
open System.Text.Json
open Suave
open Suave.Operators
open Suave.RequestErrors
open Suave.Router
open Suave.Successful

let badRequest: WebPart = BAD_REQUEST ""
let unsupportedMediaType: WebPart = UNSUPPORTED_MEDIA_TYPE ""

let json value : WebPart =
    ok (JsonSerializer.SerializeToUtf8Bytes value)
    >=> Writers.setMimeType "application/json"

let mediaType (req: HttpRequest) =
    match req.header "content-type" with
    | Choice1Of2 value -> value.Split(';').[0].Trim().ToLowerInvariant()
    | Choice2Of2 _ -> ""

let isJson (mediaType: string) =
    mediaType = "application/json"
    || mediaType.EndsWith "+json"
    || mediaType = "text/x-json"
    || mediaType = "application/jsonrequest"

let getUser: WebPart =
    fun ctx ->
        match routeParam "id" ctx with
        | Some id when id.Length = 8 && String.forall Char.IsAsciiDigit id -> json {| id = id |} ctx
        | _ -> badRequest ctx

let serialize: WebPart =
    request (fun req ->
        match req.query with
        | [ "seed", Some seed ] when seed.Length = 8 && String.forall Char.IsAsciiLetterLower seed ->
            json (Array.init 100 (fun _ -> {| seed = seed |}))
        | _ -> badRequest)

/// The sum of the 100 item IDs, or None when the body does not have the expected shape.
let checksum (body: byte[]) =
    let itemId (item: JsonElement) =
        match item.TryGetProperty "id" with
        | true, id when id.ValueKind = JsonValueKind.Number ->
            match id.TryGetDecimal() with
            | true, n when n >= 0M && n <= 1000000M && Decimal.IsInteger n -> Some(int64 n)
            | _ -> None
        | _ -> None

    try
        use doc = JsonDocument.Parse(ReadOnlyMemory body)
        let ids = doc.RootElement.GetProperty("items").EnumerateArray() |> Seq.map itemId |> Seq.toArray

        if ids.Length = 100 && Array.forall Option.isSome ids then
            Some(Array.sumBy Option.get ids)
        else
            None
    with
    | :? JsonException
    | :? InvalidOperationException
    | :? Collections.Generic.KeyNotFoundException -> None

let deserialize: WebPart =
    request (fun req ->
        if not (isJson (mediaType req)) then unsupportedMediaType
        elif req.rawQuery <> "" then badRequest
        else
            RequestBody.read (request (fun req ->
                match checksum req.rawForm with
                | Some sum -> json {| count = 100; checksum = sum |}
                | None -> badRequest)))

/// Hashes the uploaded file in chunks, and takes its first and last bytes.
let describe (upload: HttpUpload) =
    use file = File.OpenHandle upload.tempFilePath
    use hash = IncrementalHash.CreateHash HashAlgorithmName.SHA256
    let buffer = ArrayPool<byte>.Shared.Rent 65536

    try
        let mutable first = Nullable<byte>()
        let mutable last = Nullable<byte>()
        let mutable offset = 0L
        let mutable count = RandomAccess.Read(file, buffer.AsSpan(), offset)

        while count > 0 do
            if offset = 0L then first <- Nullable buffer[0]
            last <- Nullable buffer[count - 1]
            hash.AppendData(buffer, 0, count)
            offset <- offset + int64 count
            count <- RandomAccess.Read(file, buffer.AsSpan(), offset)

        {| first_byte = first
           last_byte = last
           checksum = Convert.ToHexStringLower(hash.GetHashAndReset()) |}
    finally
        ArrayPool.Shared.Return buffer

let upload: WebPart =
    request (fun req ->
        if mediaType req <> "multipart/form-data" then unsupportedMediaType
        else
            RequestBody.read (request (fun req ->
                let files = req.files |> Seq.filter (fun f -> f.fieldName = "file" && f.fileName <> "") |> Seq.toList
                let isTextField = req.multiPartFields |> Seq.exists (fun (name, _) -> name = "file")

                match files with
                | [ file ] when not isTextField -> json (describe file)
                | _ -> badRequest)))

let app: WebPart =
    router {
        get "/" (OK "")
        get "/user/:id" getUser
        post "/user" (OK "")
        get "/serialization" serialize
        post "/deserialization" deserialize
        post "/upload" upload
    }

let config =
    { defaultConfig with
        bindings = [ HttpBinding.createSimple HTTP "0.0.0.0" 3000 ]
        hideHeader = true }

// Lets the handlers check the media type before the body is parsed, and accept chunked uploads.
Globals.readRequestBodiesOnDemand <- true

startWebServer config app
