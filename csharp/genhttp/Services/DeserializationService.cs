using System.Text.Json;

using GenHTTP.Api.Content;
using GenHTTP.Api.Protocol;

using GenHTTP.Modules.Reflection;
using GenHTTP.Modules.Webservices;

using web.Infrastructure;

namespace web.Services;

public sealed class DeserializationService
{
    private const int ExpectedItems = 100;

    private const int MaxId = 1_000_000;

    [ResourceMethod(Method.Post)]
    public async ValueTask<ItemSummary> Summarize(IRequest request)
    {
        if (!request.HasJsonBody())
        {
            throw new ProviderException(ResponseStatus.UnsupportedMediaType, "Expected a JSON document");
        }

        if (request.Header.Query.Count > 0)
        {
            throw new ProviderException(ResponseStatus.BadRequest, "Query parameters are not supported");
        }

        var body = request.GetBody(HeaderAccess.Release) ?? throw Invalid();

        return Summarize((await body.AsMemoryAsync()).Span);
    }

    private static ItemSummary Summarize(ReadOnlySpan<byte> json)
    {
        try
        {
            var reader = new Utf8JsonReader(json);

            ItemSummary? summary = null;

            reader.Read();

            Expect(ref reader, JsonTokenType.StartObject);

            while (reader.Read() && reader.TokenType == JsonTokenType.PropertyName)
            {
                var isItems = reader.ValueTextEquals("items"u8);

                reader.Read();

                if (isItems)
                {
                    summary = ReadItems(ref reader);
                }
                else
                {
                    reader.Skip();
                }
            }

            // fails if the object is followed by anything else
            reader.Read();

            return summary ?? throw Invalid();
        }
        catch (JsonException)
        {
            throw Invalid();
        }
    }

    private static ItemSummary ReadItems(ref Utf8JsonReader reader)
    {
        Expect(ref reader, JsonTokenType.StartArray);

        var count = 0;
        var checksum = 0L;

        while (reader.Read() && reader.TokenType != JsonTokenType.EndArray)
        {
            checksum += ReadItem(ref reader);
            count++;
        }

        return (count == ExpectedItems) ? new ItemSummary(count, checksum) : throw Invalid();
    }

    private static int ReadItem(ref Utf8JsonReader reader)
    {
        Expect(ref reader, JsonTokenType.StartObject);

        int? id = null;

        while (reader.Read() && reader.TokenType == JsonTokenType.PropertyName)
        {
            var isId = reader.ValueTextEquals("id"u8);

            reader.Read();

            if (isId)
            {
                id = ReadId(ref reader);
            }
            else
            {
                reader.Skip();
            }
        }

        return id ?? throw Invalid();
    }

    private static int ReadId(ref Utf8JsonReader reader)
    {
        Expect(ref reader, JsonTokenType.Number);

        if (!reader.TryGetInt32(out var id))
        {
            // integral values may also be written as "2.0" or "2e0"
            if (!reader.TryGetDecimal(out var number) || !decimal.IsInteger(number) || number is < 0 or > MaxId)
            {
                throw Invalid();
            }

            id = (int)number;
        }

        return (id is >= 0 and <= MaxId) ? id : throw Invalid();
    }

    private static void Expect(ref Utf8JsonReader reader, JsonTokenType type)
    {
        if (reader.TokenType != type)
        {
            throw Invalid();
        }
    }

    private static ProviderException Invalid()
        => new(ResponseStatus.BadRequest, "Expected an object with 100 items and their IDs");

}
