module Contract

open System
open System.Net
open System.Text.Json
open System.Text.RegularExpressions
open System.Security.Cryptography
open System.Threading.Tasks
open Microsoft.AspNetCore.Http
open Microsoft.Net.Http.Headers

let bad (ctx: HttpContext) status =
    ctx.Response.StatusCode <- status
    Task.CompletedTask

let json (ctx: HttpContext) (value: 'a) = ctx.Response.WriteAsJsonAsync<'a>(value)
let empty (_: HttpContext) = Task.CompletedTask
let media (ctx: HttpContext) =
    (string ctx.Request.ContentType).Split(';')[0].Trim().ToLowerInvariant()

let user (ctx: HttpContext) =
    let id = string ctx.Request.RouteValues["id"]
    if Regex.IsMatch(id, @"\A[0-9]{8}\z") then json ctx {| id = id |} else bad ctx 400

let serialize (ctx: HttpContext) =
    let query = string ctx.Request.QueryString.Value
    let parts = query.TrimStart('?').Split('&')
    let pair = parts[0].Split('=', 2)
    if parts.Length <> 1 || pair.Length <> 2 || WebUtility.UrlDecode(pair[0]) <> "seed" then bad ctx 400
    else
        let seed = WebUtility.UrlDecode(pair[1])
        if not (Regex.IsMatch(seed, @"\A[a-z]{8}\z")) then bad ctx 400
        else json ctx (Array.init 100 (fun _ -> {| seed = seed |}))

let deserialize (ctx: HttpContext) : Task = task {
    let m = media ctx
    if m <> "application/json" && m <> "text/x-json" && m <> "application/jsonrequest" && not (m.EndsWith("+json")) then
        do! bad ctx 415
    elif ctx.Request.QueryString.HasValue then
        do! bad ctx 400
    else
        try
            use! doc = JsonDocument.ParseAsync(ctx.Request.Body)
            let root = doc.RootElement
            let found, items = if root.ValueKind = JsonValueKind.Object then root.TryGetProperty("items") else false, Unchecked.defaultof<JsonElement>
            if not found || items.ValueKind <> JsonValueKind.Array || items.GetArrayLength() <> 100 then
                do! bad ctx 400
            else
                let mutable sum = 0L
                let mutable valid = true
                for item in items.EnumerateArray() do
                    let hasId, id = if item.ValueKind = JsonValueKind.Object then item.TryGetProperty("id") else false, Unchecked.defaultof<JsonElement>
                    if not hasId || id.ValueKind <> JsonValueKind.Number then valid <- false
                    else
                        let ok, n = id.TryGetDecimal()
                        if not ok || n < 0M || n > 1000000M || n <> Decimal.Truncate(n) then valid <- false
                        else sum <- sum + int64 n
                if valid then do! json ctx {| count = 100; checksum = sum |}
                else do! bad ctx 400
        with :? JsonException -> do! bad ctx 400
} :> Task

let upload (ctx: HttpContext) : Task = task {
    if media ctx <> "multipart/form-data" then do! bad ctx 415
    else
        try
            let mutable contentType = Unchecked.defaultof<MediaTypeHeaderValue>
            if not (MediaTypeHeaderValue.TryParse(ctx.Request.ContentType, &contentType)) || not contentType.Boundary.HasValue then
                do! bad ctx 400
            else
                let! form = ctx.Request.ReadFormAsync(ctx.RequestAborted)
                let files = form.Files.GetFiles("file") |> Seq.filter (fun f -> not (String.IsNullOrEmpty f.FileName)) |> Seq.toArray
                if files.Length <> 1 || form.ContainsKey("file") then do! bad ctx 400
                else
                    use stream = files[0].OpenReadStream()
                    use hash = IncrementalHash.CreateHash(HashAlgorithmName.SHA256)
                    let buffer = Array.zeroCreate<byte> 65536
                    let mutable first: Nullable<int> = Nullable()
                    let mutable last: Nullable<int> = Nullable()
                    let mutable reading = true
                    while reading do
                        let! n = stream.ReadAsync(buffer.AsMemory(), ctx.RequestAborted)
                        if n = 0 then reading <- false
                        else
                            if not first.HasValue then first <- Nullable(int buffer[0])
                            last <- Nullable(int buffer[n-1])
                            hash.AppendData(buffer, 0, n)
                    do! json ctx {| first_byte = first; last_byte = last; checksum = Convert.ToHexStringLower(hash.GetHashAndReset()) |}
        with
        | :? System.IO.InvalidDataException -> do! bad ctx 400
        | :? System.IO.IOException -> do! bad ctx 400
} :> Task
