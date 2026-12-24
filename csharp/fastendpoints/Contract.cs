using System.Globalization;
using System.Security.Cryptography;
using System.Text.Json;
using System.Text.RegularExpressions;
using Microsoft.AspNetCore.Http;
using Microsoft.Net.Http.Headers;

public static class Contract
{
    private static Task Bad(HttpContext ctx, int status = 400)
    {
        ctx.Response.StatusCode = status;
        return Task.CompletedTask;
    }

    private static string MediaType(HttpRequest request) =>
        (request.ContentType ?? "").Split(';', 2)[0].Trim().ToLowerInvariant();

    public static Task Empty(HttpContext ctx) => Task.CompletedTask;

    public static Task User(HttpContext ctx)
    {
        var id = ctx.Request.RouteValues["id"]?.ToString() ?? "";
        if (!Regex.IsMatch(id, @"\A[0-9]{8}\z")) return Bad(ctx);
        return ctx.Response.WriteAsJsonAsync(new { id }, ctx.RequestAborted);
    }

    public static Task Serialize(HttpContext ctx)
    {
        var query = (ctx.Request.QueryString.Value ?? "").TrimStart('?').Split('&');
        if (query.Length != 1) return Bad(ctx);
        var pair = query[0].Split('=', 2);
        if (pair.Length != 2 || System.Net.WebUtility.UrlDecode(pair[0]) != "seed") return Bad(ctx);
        var seed = System.Net.WebUtility.UrlDecode(pair[1]);
        if (!Regex.IsMatch(seed, @"\A[a-z]{8}\z")) return Bad(ctx);
        return ctx.Response.WriteAsJsonAsync(Enumerable.Range(0, 100).Select(_ => new { seed }), ctx.RequestAborted);
    }

    public static async Task Deserialize(HttpContext ctx)
    {
        var media = MediaType(ctx.Request);
        if (media != "application/json" && media != "text/x-json" && media != "application/jsonrequest" && !media.EndsWith("+json"))
        { await Bad(ctx, 415); return; }
        if (ctx.Request.QueryString.HasValue) { await Bad(ctx); return; }
        try
        {
            using var doc = await JsonDocument.ParseAsync(ctx.Request.Body, cancellationToken: ctx.RequestAborted);
            if (doc.RootElement.ValueKind != JsonValueKind.Object || !doc.RootElement.TryGetProperty("items", out var items) ||
                items.ValueKind != JsonValueKind.Array || items.GetArrayLength() != 100) { await Bad(ctx); return; }
            long checksum = 0;
            foreach (var item in items.EnumerateArray())
            {
                if (item.ValueKind != JsonValueKind.Object || !item.TryGetProperty("id", out var id) ||
                    id.ValueKind != JsonValueKind.Number || !id.TryGetDecimal(out var n) || n < 0 || n > 1000000 || n != decimal.Truncate(n))
                { await Bad(ctx); return; }
                checksum += (long)n;
            }
            await ctx.Response.WriteAsJsonAsync(new { count = 100, checksum }, ctx.RequestAborted);
        }
        catch (JsonException) { await Bad(ctx); }
    }

    public static async Task Upload(HttpContext ctx)
    {
        if (MediaType(ctx.Request) != "multipart/form-data") { await Bad(ctx, 415); return; }
        try
        {
            if (!MediaTypeHeaderValue.TryParse(ctx.Request.ContentType, out var type) || !type.Boundary.HasValue)
            { await Bad(ctx); return; }
            var form = await ctx.Request.ReadFormAsync(ctx.RequestAborted);
            var files = form.Files.GetFiles("file").Where(f => !string.IsNullOrEmpty(f.FileName)).ToArray();
            if (files.Length != 1 || form.ContainsKey("file")) { await Bad(ctx); return; }
            using var stream = files[0].OpenReadStream();
            using var hash = IncrementalHash.CreateHash(HashAlgorithmName.SHA256);
            var buffer = new byte[65536];
            int? first = null, last = null;
            int n;
            while ((n = await stream.ReadAsync(buffer, ctx.RequestAborted)) > 0)
            {
                first ??= buffer[0];
                last = buffer[n - 1];
                hash.AppendData(buffer, 0, n);
            }
            await ctx.Response.WriteAsJsonAsync(new { first_byte = first, last_byte = last, checksum = Convert.ToHexStringLower(hash.GetHashAndReset()) }, ctx.RequestAborted);
        }
        catch (InvalidDataException) { await Bad(ctx); }
        catch (IOException) { await Bad(ctx); }
    }
}
