using System.Security.Cryptography;
using System.Text.Json;
using System.Text.Json.Serialization;
using Enigma;

// v2 six-route benchmark scenario. See SCENARIO.md.
var app = new EnigmaApp(new EnigmaOptions
{
    Development = false, // no error pages, no route table
    Log = false,         // no banner, no warnings
    MaxBodySize = 16 * 1024 * 1024,
});

// 1. Static routing
app.Get("/", static (req, res) => res.End());

// 2. Dynamic routing
app.Get("/user/:id", static (req, res) =>
{
    string id = req.Param("id") ?? "";
    if (!Scenario.IsValidId(id))
    {
        throw new HttpException(400, "id must be exactly eight ASCII digits");
    }

    return res.Json(new IdResponse(id), ScenarioJson.Default.IdResponse);
});

// 3. Method dispatch
app.Post("/user", static (req, res) => res.End());

// GET /user has no ID, so it is a missing route (404) rather than 405 even though POST /user exists.
app.Get("/user", static (req, res) => throw new HttpException(404, "not found"));

// 4. JSON serialization
app.Get("/serialization", static (req, res) =>
{
    string seed = Scenario.ReadSeed(req);
    var items = new SeedItem[100];
    for (int i = 0; i < items.Length; i++)
    {
        items[i] = new SeedItem(seed);
    }

    return res.Json(items, ScenarioJson.Default.SeedItemArray);
});

// 5. JSON deserialization
app.Post("/deserialization", static (req, res) =>
{
    if (!Scenario.IsJsonMediaType(req.ContentType))
    {
        throw new HttpException(415, "Content-Type must be a JSON media type");
    }

    if (req.QueryString.Length > 0)
    {
        throw new HttpException(400, "query parameters are not accepted");
    }

    (int count, long checksum) = Scenario.SumIds(req.BodyMemory);
    return res.Json(new SumResponse(count, checksum), ScenarioJson.Default.SumResponse);
});

// 6. Multipart upload. 256 KiB files plus framing fit comfortably in 32 MiB.
app.Post("/upload", static (req, res) =>
{
    string? ct = req.ContentType;
    if (!Scenario.IsMultipartFormData(ct))
    {
        throw new HttpException(415, "Content-Type must be multipart/form-data");
    }

    Scenario.CheckBoundary(ct!);

    FormData form = req.Form(); // throws 400 for a malformed body

    UploadedFile? file = null;
    int named = 0;
    foreach (FormField f in form.Fields)
    {
        if (f.Name == "file")
        {
            named++; // a text field cannot supply the file
        }
    }

    foreach (UploadedFile f in form.Files)
    {
        if (f.Name == "file" && f.FileName.Length > 0) // filename="" is an unselected input
        {
            named++;
            file = f;
        }
    }

    if (named != 1 || file is null)
    {
        throw new HttpException(400, "exactly one uploaded part named 'file' is required");
    }

    ReadOnlySpan<byte> data = file.Data.Span;
    int? first = data.IsEmpty ? null : data[0];
    int? last = data.IsEmpty ? null : data[^1];
    string checksum = Convert.ToHexStringLower(SHA256.HashData(data));
    return res.Json(new UploadResponse(first, last, checksum), ScenarioJson.Default.UploadResponse);
}).MaxBody(32 * 1024 * 1024);

int port = int.TryParse(Environment.GetEnvironmentVariable("PORT"), out int p) ? p : 3000;
app.Listen(port);

// ------------------------------------------------------------------------------------------------------------

sealed record IdResponse([property: JsonPropertyName("id")] string Id);

sealed record SeedItem([property: JsonPropertyName("seed")] string Seed);

sealed record SumResponse(
    [property: JsonPropertyName("count")] int Count,
    [property: JsonPropertyName("checksum")] long Checksum);

sealed record UploadResponse(
    [property: JsonPropertyName("first_byte")] int? FirstByte,
    [property: JsonPropertyName("last_byte")] int? LastByte,
    [property: JsonPropertyName("checksum")] string Checksum);

[JsonSerializable(typeof(IdResponse))]
[JsonSerializable(typeof(SeedItem[]))]
[JsonSerializable(typeof(SumResponse))]
[JsonSerializable(typeof(UploadResponse))]
sealed partial class ScenarioJson : JsonSerializerContext;

static class Scenario
{
    public static bool IsValidId(string id)
    {
        if (id.Length != 8)
        {
            return false;
        }

        foreach (char c in id)
        {
            if (c is < '0' or > '9')
            {
                return false;
            }
        }

        return true;
    }

    /// <summary>Exactly one query parameter, named seed (after percent-decoding), with eight lowercase ASCII letters.</summary>
    public static string ReadSeed(Request req)
    {
        string? seed = null;
        foreach (KeyValuePair<string, string> kv in req.QueryPairs())
        {
            if (seed is not null || kv.Key != "seed")
            {
                throw new HttpException(400, "exactly one query parameter, 'seed', is accepted");
            }

            seed = kv.Value;
        }

        if (seed is null || seed.Length != 8)
        {
            throw new HttpException(400, "seed must be eight lowercase letters");
        }

        foreach (char c in seed)
        {
            if (c is < 'a' or > 'z')
            {
                throw new HttpException(400, "seed must be eight lowercase letters");
            }
        }

        return seed;
    }

    private static string MediaType(string? contentType)
    {
        if (contentType is null)
        {
            return "";
        }

        int semi = contentType.IndexOf(';');
        return (semi < 0 ? contentType : contentType[..semi]).Trim().ToLowerInvariant();
    }

    public static bool IsJsonMediaType(string? contentType)
    {
        string mt = MediaType(contentType);
        if (mt is "application/json" or "text/x-json" or "application/jsonrequest")
        {
            return true;
        }

        int slash = mt.IndexOf('/');
        return slash > 0 && mt.Length > slash + 6 && mt.EndsWith("+json", StringComparison.Ordinal) && mt.IndexOf('/', slash + 1) < 0;
    }

    public static bool IsMultipartFormData(string? contentType) => MediaType(contentType) == "multipart/form-data";

    /// <summary>RFC 2046 boundary: 1 to 70 characters of bchars, not ending in a space.</summary>
    public static void CheckBoundary(string contentType)
    {
        string? b = null;
        foreach (KeyValuePair<string, string> p in FormParams(contentType))
        {
            if (p.Key.Equals("boundary", StringComparison.OrdinalIgnoreCase))
            {
                b = p.Value;
                break;
            }
        }

        if (string.IsNullOrEmpty(b) || b.Length > 70 || b[^1] == ' ')
        {
            throw new HttpException(400, "missing or invalid multipart boundary");
        }

        foreach (char c in b)
        {
            bool ok = c is (>= '0' and <= '9') or (>= 'a' and <= 'z') or (>= 'A' and <= 'Z')
                or '\'' or '(' or ')' or '+' or '_' or ',' or '-' or '.' or '/' or ':' or '=' or '?' or ' ';
            if (!ok)
            {
                throw new HttpException(400, "missing or invalid multipart boundary");
            }
        }
    }

    // Minimal ";key=value" / ";key=\"value\"" parser (the framework's own is internal).
    private static List<KeyValuePair<string, string>> FormParams(string header)
    {
        var result = new List<KeyValuePair<string, string>>();
        int i = header.IndexOf(';');
        if (i < 0)
        {
            return result;
        }

        i++;
        while (i < header.Length)
        {
            while (i < header.Length && header[i] is ' ' or '\t' or ';')
            {
                i++;
            }

            int eq = header.IndexOf('=', i);
            if (eq < 0)
            {
                break;
            }

            string key = header[i..eq].Trim();
            i = eq + 1;
            string value;
            if (i < header.Length && header[i] == '"')
            {
                var sb = new System.Text.StringBuilder();
                i++;
                while (i < header.Length && header[i] != '"')
                {
                    if (header[i] == '\\' && i + 1 < header.Length)
                    {
                        i++;
                    }

                    sb.Append(header[i++]);
                }

                i++;
                value = sb.ToString();
            }
            else
            {
                int end = header.IndexOf(';', i);
                end = end < 0 ? header.Length : end;
                value = header[i..end].Trim();
                i = end;
            }

            result.Add(new(key, value));
        }

        return result;
    }

    /// <summary>Validates the body against the benchmark schema and returns (item count, sum of ids).</summary>
    public static (int Count, long Checksum) SumIds(ReadOnlyMemory<byte> body)
    {
        if (body.IsEmpty)
        {
            throw new HttpException(400, "empty body");
        }

        try
        {
            using JsonDocument doc = JsonDocument.Parse(body);
            JsonElement root = doc.RootElement;
            if (root.ValueKind != JsonValueKind.Object || !root.TryGetProperty("items", out JsonElement items)
                || items.ValueKind != JsonValueKind.Array || items.GetArrayLength() != 100)
            {
                throw new HttpException(400, "body must be an object with an 'items' array of 100 objects");
            }

            long sum = 0;
            int count = 0;
            foreach (JsonElement item in items.EnumerateArray())
            {
                if (item.ValueKind != JsonValueKind.Object || !item.TryGetProperty("id", out JsonElement idEl)
                    || idEl.ValueKind != JsonValueKind.Number)
                {
                    throw new HttpException(400, "every item needs a numeric 'id'");
                }

                long id;
                if (!idEl.TryGetInt64(out id))
                {
                    // 2.0, 2e0 and friends: integral values written with a fraction or exponent.
                    if (!idEl.TryGetDecimal(out decimal d) || d != decimal.Truncate(d))
                    {
                        throw new HttpException(400, "'id' must be an integer");
                    }

                    id = (long)d;
                }

                if (id is < 0 or > 1_000_000)
                {
                    throw new HttpException(400, "'id' must be between 0 and 1000000");
                }

                sum += id;
                count++;
            }

            return (count, sum);
        }
        catch (JsonException)
        {
            throw new HttpException(400, "malformed JSON");
        }
    }
}
