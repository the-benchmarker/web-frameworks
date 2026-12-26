module Upload

open System
open System.IO
open Microsoft.AspNetCore.Http
open Microsoft.AspNetCore.WebUtilities
open Microsoft.Net.Http.Headers
open Giraffe
open Helpers

// POST /upload — hash every byte of exactly one uploaded file.
let handler : HttpHandler =
    fun (_next : HttpFunc) (ctx : HttpContext) -> task {
        let contentType = ctx.Request.ContentType
        if isNull contentType || not (contentType.StartsWith("multipart/form-data")) then
            return! respondStatus ctx 415
        else
            let boundary = extractBoundary contentType
            if not (isValidBoundary boundary) then
                return! respondStatus ctx 400
            else
                try
                    // Parse sections directly: ReadFormAsync cannot distinguish a part
                    // with filename="" (unselected, ignored) from a text part without
                    // filename (rejected), since both surface as form values.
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
                                        // Selected file part: keep a temp copy for describes.
                                        let tempPath = Path.GetTempFileName()
                                        let fileStream = File.Create(tempPath)
                                        do! section.Body.CopyToAsync(fileStream)
                                        fileStream.Dispose()
                                        candidates <- tempPath :: candidates
                                    else
                                        // Unselected file part (filename=""): ignored.
                                        do! section.Body.CopyToAsync(Stream.Null)
                                else
                                    // Text part named "file" (no filename): rejected.
                                    hasTextFilePart <- true
                                    do! section.Body.CopyToAsync(Stream.Null)
                            else
                                do! section.Body.CopyToAsync(Stream.Null)
                    match candidates with
                    | [ tempPath ] when not hasTextFilePart ->
                        try
                            let result = describeUpload tempPath
                            return! respondJson ctx result
                        finally
                            File.Delete(tempPath)
                    | _ ->
                        candidates |> List.iter (fun path -> File.Delete path)
                        return! respondStatus ctx 400
                with _ ->
                    // Multipart parse errors are client errors, not server errors.
                    return! respondStatus ctx 400
    }
