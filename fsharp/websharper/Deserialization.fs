module Deserialization

open System
open System.Text
open WebSharper.Sitelets

/// POST /deserialization
/// Content-Type must be a JSON media type (else 415), no query parameters
/// allowed (else 400), and the body must contain exactly 100 items with
/// integral numeric ids in [0, 1000000] (else 400).
let handle (ctx: Context<'T>) = async {
    let contentType = Helpers.headerValue "Content-Type" ctx
    if not (Helpers.isJsonMediaType contentType) then
        return! Helpers.errorContent 415
    elif not (ctx.Request.Get.ToList().IsEmpty) then
        return! Helpers.errorContent 400
    else
        let! body = ctx.Request.BodyText |> Async.AwaitTask
        let bytes = Encoding.UTF8.GetBytes(body)
        match Helpers.computeChecksum bytes with
        | Some sum ->
            return! Helpers.jsonContent ctx {| count = 100; checksum = sum |}
        | None ->
            return! Helpers.errorContent 400
}
