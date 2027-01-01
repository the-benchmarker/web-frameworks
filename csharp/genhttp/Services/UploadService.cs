using System.Security.Cryptography;

using GenHTTP.Api.Content;
using GenHTTP.Api.Protocol;

using GenHTTP.Modules.Reflection;
using GenHTTP.Modules.Webservices;

using web.Infrastructure;

namespace web.Services;

public sealed class UploadService
{
    private static readonly ReadOnlyMemory<byte> FileField = "file"u8.ToArray();

    [ResourceMethod(Method.Post)]
    public async ValueTask<UploadSummary> Describe(IRequest request)
    {
        if (!request.HasMultipartBody())
        {
            throw new ProviderException(ResponseStatus.UnsupportedMediaType, "Expected multipart form data");
        }

        using var reader = new MultipartReader(request, FileField);

        if (!await reader.NextFileAsync())
        {
            throw new ProviderException(ResponseStatus.BadRequest, "Expected a file");
        }

        return await DescribeAsync(reader);
    }

    private static async ValueTask<UploadSummary> DescribeAsync(MultipartReader reader)
    {
        using var hash = IncrementalHash.CreateHash(HashAlgorithmName.SHA256);

        byte? first = null, last = null;

        ReadOnlyMemory<byte> content;

        while (!(content = await reader.ReadAsync()).IsEmpty)
        {
            first ??= content.Span[0];
            last = content.Span[^1];

            hash.AppendData(content.Span);
        }

        return new UploadSummary(first, last, GetChecksum(hash));
    }

    private static string GetChecksum(IncrementalHash hash)
    {
        Span<byte> checksum = stackalloc byte[SHA256.HashSizeInBytes];

        hash.GetHashAndReset(checksum);

        return Convert.ToHexStringLower(checksum);
    }

}
