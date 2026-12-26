module Helpers

open System
open System.IO
open System.Text
open System.Text.Json
open WebSharper
open WebSharper.Core
open WebSharper.Sitelets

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
                        | true, n when n >= 0M && n <= 1000000M && Decimal.IsInteger n -> Some (int n)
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

/// The value of a request header, looked up case-insensitively.
let headerValue (name: string) (ctx: Context<'T>) : string =
    ctx.Request.Headers
    |> Seq.tryFind (fun h -> String.Equals(h.Name, name, StringComparison.OrdinalIgnoreCase))
    |> Option.map (fun h -> h.Value)
    |> Option.defaultValue null

/// A JSON response serialized with the framework's JSON provider,
/// written without a byte-order mark.
let jsonContent (ctx: Context<'T>) (value: 'U) =
    let encoder = ctx.Json.GetEncoder<'U>()
    let json = Json.Stringify(encoder.Encode(value))
    let bytes = Encoding.UTF8.GetBytes(json)
    Content.Custom(
        Http.Status.Ok,
        [Http.Header.Custom "Content-Type" "application/json"],
        fun (s: Stream) -> s.Write(bytes, 0, bytes.Length))

/// An empty 200 response.
let emptyContent () =
    Content.Custom(Http.Status.Ok, Seq.empty<Http.Header>, fun (_: Stream) -> ())

/// An error response with the given status code and an empty body.
let errorContent (code: int) =
    Content.Custom(Http.Status.Custom code None, Seq.empty<Http.Header>, fun (_: Stream) -> ())
