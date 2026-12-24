open Suave
open Suave.Filters
open Suave.Operators
open Suave.Successful
open Suave.RequestErrors
open Suave.Writers
open System
open System.IO
open System.Net
open System.Security.Cryptography
open System.Text.Json
open System.Text.RegularExpressions

let json value = OK (JsonSerializer.Serialize(value)) >=> setMimeType "application/json"
let bad = BAD_REQUEST ""
let unsupported = UNSUPPORTED_MEDIA_TYPE ""
let media (req: HttpRequest) =
    match req.header "content-type" with
    | Choice1Of2 value -> value.Split(';')[0].Trim().ToLowerInvariant()
    | _ -> ""
let isJson value =
    value = "application/json" || value = "text/x-json" || value = "application/jsonrequest" ||
    Regex.IsMatch(value, @"\A[^/\s]+/[^/\s]+\+json\z")
let serialize = request (fun req ->
    match req.query with
    | [("seed", Some seed)] when Regex.IsMatch(seed, @"\A[a-z]{8}\z") ->
        json (Array.init 100 (fun _ -> {| seed = seed |}))
    | _ -> bad)
let deserialize = request (fun req ->
    if not (isJson (media req)) then unsupported
    elif not (List.isEmpty req.query) then bad
    else
        try
            use doc = JsonDocument.Parse(ReadOnlyMemory<byte>(req.rawForm))
            let root = doc.RootElement
            let items = root.GetProperty("items")
            if root.ValueKind <> JsonValueKind.Object || items.ValueKind <> JsonValueKind.Array || items.GetArrayLength() <> 100 then bad
            else
                let mutable sum = 0L
                let mutable valid = true
                for item in items.EnumerateArray() do
                    let mutable id = Unchecked.defaultof<JsonElement>
                    if item.ValueKind <> JsonValueKind.Object || not (item.TryGetProperty("id", &id)) || id.ValueKind <> JsonValueKind.Number then valid <- false
                    else
                        let mutable n = 0M
                        if not (id.TryGetDecimal(&n)) || n < 0M || n > 1000000M || n <> Decimal.Truncate(n) then valid <- false
                        else sum <- sum + int64 n
                if valid then json {| count = 100; checksum = sum |} else bad
        with _ -> bad)
let upload = request (fun req ->
    let files = req.files |> List.filter (fun f -> f.fieldName = "file" && f.fileName <> "")
    try
      try
        if media req <> "multipart/form-data" then unsupported
        elif files.Length <> 1 || (req.multiPartFields |> List.exists (fun (name, _) -> name = "file")) then bad
        else
            let bytes = File.ReadAllBytes(files.Head.tempFilePath)
            let first = if bytes.Length = 0 then Nullable() else Nullable(int bytes[0])
            let last = if bytes.Length = 0 then Nullable() else Nullable(int bytes[bytes.Length-1])
            let checksum = Convert.ToHexStringLower(SHA256.HashData(bytes))
            json {| first_byte = first; last_byte = last; checksum = checksum |}
      with _ -> bad
    finally
        for file in req.files do
            try File.Delete(file.tempFilePath) with _ -> ())
let app = choose [
    GET >=> path "/" >=> OK ""
    GET >=> pathScan "/user/%s" (fun id ->
        if Regex.IsMatch(id, @"\A[0-9]{8}\z") then json {| id = id |} else bad)
    POST >=> path "/user" >=> OK ""
    GET >=> path "/serialization" >=> serialize
    POST >=> path "/deserialization" >=> deserialize
    POST >=> path "/upload" >=> upload
]
let config = { defaultConfig with bindings = [HttpBinding.createSimple HTTP "0.0.0.0" 3000]; hideHeader = true }
startWebServer config app
