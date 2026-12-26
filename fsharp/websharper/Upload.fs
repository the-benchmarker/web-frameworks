module Upload

open System
open System.Buffers
open System.IO
open System.Security.Cryptography
open WebSharper
open WebSharper.Sitelets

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

/// POST /upload
/// Content-Type must be multipart/form-data (else 415) with a valid RFC 2046
/// boundary (else 400). Exactly one selected file part named "file" is required:
/// parts with filename="" are unselected inputs and are ignored, while a text
/// part named "file" with a non-empty value is rejected with 400. Any multipart
/// parse error is a 400, never a 500.
let handle (ctx: Context<'T>) =
    let contentType = Helpers.headerValue "Content-Type" ctx
    if isNull contentType || not (contentType.StartsWith("multipart/form-data")) then
        Helpers.errorContent 415
    else
        let boundary = extractBoundary contentType
        if not (isValidBoundary boundary) then
            Helpers.errorContent 400
        else
            try
                // The framework's uploaded-file API surfaces selected file parts
                // (with a filename) in Files; unselected inputs (filename="") and
                // text parts surface as form values in Post. A text part named
                // "file" with a non-empty value is rejected; an empty-valued
                // "file" entry is an unselected input and is ignored.
                let files =
                    ctx.Request.Files
                    |> Seq.filter (fun f -> f.Key = "file")
                    |> Seq.toList
                let textFileParts =
                    ctx.Request.Post.ToList()
                    |> List.filter (fun (k, v) -> k = "file" && v <> "")
                if files.Length = 1 && textFileParts.IsEmpty then
                    let tempPath = Path.GetTempFileName()
                    try
                        files.[0].SaveAs(tempPath)
                        let result = describeUpload tempPath
                        Helpers.jsonContent ctx result
                    finally
                        File.Delete(tempPath)
                else
                    Helpers.errorContent 400
            with _ ->
                Helpers.errorContent 400
