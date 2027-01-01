using System.Text;

using GenHTTP.Api.Protocol;

namespace web.Infrastructure;

public static class MediaTypes
{
    private static readonly ContentType MultipartFormData = new("multipart/form-data");

    private static readonly ContentType TextJson = new("text/x-json");

    private static readonly ContentType JsonRequest = new("application/jsonrequest");

    public static bool HasMultipartBody(this IRequest request) => GetMediaType(request) == MultipartFormData;

    public static bool HasJsonBody(this IRequest request)
    {
        var type = GetMediaType(request);

        return type == ContentType.ApplicationJson || type == TextJson || type == JsonRequest || HasJsonSuffix(type.Bytes.Span);
    }

    private static bool HasJsonSuffix(ReadOnlySpan<byte> type)
        => type.Contains((byte)'/') && type.Length > 5 && Ascii.EqualsIgnoreCase(type[^5..], "+json"u8);

    private static ContentType GetMediaType(IRequest request)
    {
        var header = request.Header.Headers.GetEntry(KnownHeaders.ContentType);

        if (header == null)
        {
            return default;
        }

        var value = header.Value.Bytes;

        var end = value.Span.IndexOf((byte)';');

        return new((end < 0 ? value : value[..end]).TrimEnd(" \t"u8));
    }

}
