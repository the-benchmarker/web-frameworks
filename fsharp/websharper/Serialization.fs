module Serialization

open WebSharper.Sitelets

/// GET /serialization?seed=xxxxxxxx
/// Only a single query parameter named exactly "seed" (case-sensitive) holding
/// eight lowercase ASCII letters is accepted; anything else is a 400.
/// Repeated names are detected before the framework collapses them: the
/// collapsed value of repeated parameters contains a comma, which can never
/// be a valid seed.
let handle (ctx: Context<'T>) =
    let pairs = ctx.Request.Get.ToList()
    let seeds = pairs |> List.filter (fun (k, _) -> k = "seed")
    if pairs.Length = 1 && seeds.Length = 1 then
        let seed = snd seeds.[0]
        if Helpers.isValidSeed seed then
            let items = Array.init 100 (fun _ -> {| seed = seed |})
            Helpers.jsonContent ctx items
        else
            Helpers.errorContent 400
    else
        Helpers.errorContent 400
