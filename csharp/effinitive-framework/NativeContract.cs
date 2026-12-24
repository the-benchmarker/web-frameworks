using System.Security.Cryptography;
using System.Text;
using System.Text.Json;
using System.Text.RegularExpressions;
using Microsoft.AspNetCore.WebUtilities;
using Microsoft.Net.Http.Headers;

public static class NativeContract
{
    public sealed record Result(int Status, byte[] Body, bool Json = false);
    static Result Empty(int status = 200) => new(status, []);
    static Result Json(object value) => new(200, JsonSerializer.SerializeToUtf8Bytes(value), true);
    static string Decode(string value) => Uri.UnescapeDataString(value.Replace("+", " "));
    static string Media(string type) => type.Split(';', 2)[0].Trim().ToLowerInvariant();
    static bool IsJson(string media) => media is "application/json" or "text/x-json" or "application/jsonrequest" ||
        Regex.IsMatch(media, @"\A[^/\s]+/[^/\s]+\+json\z");

    public static async Task<Result> Execute(string method, string target, string contentType, Stream body)
    {
        var parts = target.Split('?', 2);
        var path = parts[0];
        var query = parts.Length == 2 ? parts[1] : "";
        if ((method == "GET" && path == "/") || (method == "POST" && path == "/user")) return Empty();
        if (method == "GET" && path.StartsWith("/user/", StringComparison.Ordinal))
        {
            var id = Uri.UnescapeDataString(path[6..]);
            return Regex.IsMatch(id, @"\A[0-9]{8}\z") ? Json(new { id }) : Empty(400);
        }
        if (method == "GET" && path == "/serialization")
        {
            var pair = query.Split('&');
            if (pair.Length != 1) return Empty(400);
            var entry = pair[0].Split('=', 2);
            if (entry.Length != 2 || Decode(entry[0]) != "seed") return Empty(400);
            var seed = Decode(entry[1]);
            if (!Regex.IsMatch(seed, @"\A[a-z]{8}\z")) return Empty(400);
            return Json(Enumerable.Range(0, 100).Select(_ => new { seed }).ToArray());
        }
        if (method == "POST" && path == "/deserialization")
        {
            if (!IsJson(Media(contentType))) return Empty(415);
            if (query.Length != 0) return Empty(400);
            try
            {
                using var doc = await JsonDocument.ParseAsync(body);
                var root = doc.RootElement;
                if (root.ValueKind != JsonValueKind.Object || !root.TryGetProperty("items", out var items) ||
                    items.ValueKind != JsonValueKind.Array || items.GetArrayLength() != 100) return Empty(400);
                long checksum = 0;
                foreach (var item in items.EnumerateArray())
                {
                    if (item.ValueKind != JsonValueKind.Object || !item.TryGetProperty("id", out var id) ||
                        id.ValueKind != JsonValueKind.Number || !id.TryGetDecimal(out var n) ||
                        n < 0 || n > 1000000 || n != decimal.Truncate(n)) return Empty(400);
                    checksum += (long)n;
                }
                return Json(new { count = 100, checksum });
            }
            catch (Exception e) when (e is JsonException or IOException) { return Empty(400); }
        }
        if (method == "POST" && path == "/upload")
        {
            if (Media(contentType) != "multipart/form-data") return Empty(415);
            try
            {
                if (!MediaTypeHeaderValue.TryParse(contentType, out var type)) return Empty(400);
                var boundary = HeaderUtilities.RemoveQuotes(type.Boundary).Value;
                if (string.IsNullOrEmpty(boundary) || boundary.Length > 70 ||
                    !Regex.IsMatch(boundary, @"\A[0-9A-Za-z'()+_,./:=? -]*[0-9A-Za-z'()+_,./:=?-]\z")) return Empty(400);
                var reader = new MultipartReader(boundary, body);
                var count = 0;
                int? first = null, last = null;
                string? checksum = null;
                MultipartSection? section;
                while ((section = await reader.ReadNextSectionAsync()) != null)
                {
                    if (!ContentDispositionHeaderValue.TryParse(section.ContentDisposition, out var disposition) ||
                        HeaderUtilities.RemoveQuotes(disposition.Name).Value != "file") continue;
                    if (!disposition.FileName.HasValue && !disposition.FileNameStar.HasValue) return Empty(400);
                    var filename = HeaderUtilities.RemoveQuotes(disposition.FileNameStar.HasValue ? disposition.FileNameStar : disposition.FileName).Value;
                    if (string.IsNullOrEmpty(filename)) continue;
                    if (++count != 1) return Empty(400);
                    using var hash = IncrementalHash.CreateHash(HashAlgorithmName.SHA256);
                    var buffer = new byte[65536];
                    int length;
                    while ((length = await section.Body.ReadAsync(buffer)) > 0)
                    {
                        first ??= buffer[0];
                        last = buffer[length - 1];
                        hash.AppendData(buffer, 0, length);
                    }
                    checksum = Convert.ToHexStringLower(hash.GetHashAndReset());
                }
                return count == 1 ? Json(new { first_byte = first, last_byte = last, checksum }) : Empty(400);
            }
            catch (Exception e) when (e is InvalidDataException or IOException or ArgumentException) { return Empty(400); }
        }
        return Empty(404);
    }
}
