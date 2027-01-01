using System.Text;

using GenHTTP.Api.Content;
using GenHTTP.Api.Protocol;

using GenHTTP.Modules.Webservices;

using web.Infrastructure;

namespace web.Services;

public sealed class SerializationService
{

    [ResourceMethod]
    public IResponseBuilder Get(IRequest request)
    {
        var seed = ReadSeed(request.Header.Query);

        return request.Respond()
                      .Content(SeedContent.Rent(seed));
    }

    // the query is read directly, as a method argument would neither notice additional parameters nor an encoded name
    private static string ReadSeed(IRequestQuery query)
    {
        if (query.Count == 1)
        {
            var entry = query.GetMemoryEntry(0);

            // does not allocate unless there is something to be decoded
            var name = PercentEncoding.Decode(entry.Key, decodePlus: true).Span;
            var seed = PercentEncoding.Decode(entry.Value, decodePlus: true).Span;

            if (name.SequenceEqual("seed"u8) && seed.Length == 8 && !seed.ContainsAnyExceptInRange((byte)'a', (byte)'z'))
            {
                return Encoding.ASCII.GetString(seed);
            }
        }

        throw new ProviderException(ResponseStatus.BadRequest, "Expected a single seed consisting of eight lowercase letters");
    }

}
