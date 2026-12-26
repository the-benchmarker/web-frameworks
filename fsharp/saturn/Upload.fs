module Upload

open System
open System.IO
open System.Text.Json
open Microsoft.AspNetCore.Http
open Microsoft.AspNetCore.WebUtilities
open Microsoft.Net.Http.Headers
open Giraffe.Core
open Helpers

// POST /upload handler: multipart handling.
// Parses sections directly with MultipartReader because ReadFormAsync cannot
// distinguish a part with filename="" (unselected, ignored) from a text part
// without filename (rejected), since both surface as form values.
let private handleUpload (ctx: HttpContext) (contentType: string) = task {
    let boundary = extractBoundary contentType
    if not (isValidBoundary boundary) then
        ctx.Response.StatusCode <- 400
    else
        try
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
                                // Selected file part: keep it as a candidate.
                                let tempPath = Path.GetTempFileName()
                                let fileStream = File.Create(tempPath)
                                do! section.Body.CopyToAsync(fileStream)
                                fileStream.Dispose()
                                candidates <- tempPath :: candidates
                            else
                                // Unselected part (filename=""): ignore.
                                do! section.Body.CopyToAsync(Stream.Null)
                        else
                            // Text part named "file" (no filename): reject.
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
            // Multipart parse errors must return 400, not 500.
            ctx.Response.StatusCode <- 400
}

let handler: HttpHandler =
    fun (_next: HttpFunc) (ctx: HttpContext) -> task {
        let contentType = ctx.Request.ContentType
        if isNull contentType || not (contentType.StartsWith("multipart/form-data")) then
            ctx.Response.StatusCode <- 415
            return Some ctx
        else
            do! handleUpload ctx contentType
            return Some ctx
    }
