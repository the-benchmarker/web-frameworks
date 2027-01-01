using GenHTTP.Api.Protocol;

using GenHTTP.Modules.Conversion.Serializers.Json;
using GenHTTP.Modules.IO.Pooling;

namespace web.Infrastructure;

/// <summary>
/// Serializes a list of 100 items. The list is part of the pooled
/// content, so it is populated but not allocated per request.
/// </summary>
public sealed class SeedContent : PooledContent<SeedContent>, IResponseContent
{
    private readonly SeedItem[] _items = new SeedItem[100];

    private readonly JsonContent _json;

    #region Get-/Setters

    public ulong? Length => _json.Length;

    public ContentType? Type => _json.Type;

    public ReadOnlyMemory<byte>? Encoding => _json.Encoding;

    #endregion

    #region Initialization

    private SeedContent()
    {
        _json = new JsonContent(_items, ModelContext.Default.Options);
    }

    public static SeedContent Rent(string seed)
    {
        var content = FromPool(static () => new SeedContent());

        content._items.AsSpan().Fill(new SeedItem(seed));

        return content;
    }

    #endregion

    #region Functionality

    public ValueTask<ulong?> CalculateChecksumAsync() => new((ulong)_items[0].GetHashCode());

    public ValueTask WriteAsync(IResponseSink sink) => _json.WriteAsync(sink);

    protected override void Reset() => _items.AsSpan().Clear();

    #endregion

}
