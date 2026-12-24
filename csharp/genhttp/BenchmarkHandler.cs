using System.Text;
using GenHTTP.Api.Content;
using GenHTTP.Api.Infrastructure;
using GenHTTP.Api.Protocol;
using GenHTTP.Modules.IO;

namespace web;

internal sealed class BenchmarkHandler : IHandler
{
    public ValueTask PrepareAsync(IServer server) => ValueTask.CompletedTask;
    public async ValueTask<IResponse> HandleAsync(IRequest request)
    {
        var method = request.Header.Method == RequestMethod.Get ? "GET" :
            request.Header.Method == RequestMethod.Post ? "POST" : "";
        var target = request.Header.Target;
        var path = "";
        while (target.Current.HasValue)
        {
            path += "/" + target.Current.Value.Decode();
            target.Advance();
        }
        if (path.Length == 0) path = "/";
        var query = new List<string>();
        var entries = request.Header.Query;
        for (var i = 0; i < entries.Count; i++)
        {
            var (key, value) = entries.GetStringEntry(i);
            query.Add(Uri.EscapeDataString(key) + "=" + Uri.EscapeDataString(value));
        }
        if (query.Count > 0) path += "?" + string.Join("&", query);
        var headers = request.Header.Headers;
        var contentType = "";
        for (var i = 0; i < headers.Count; i++)
        {
            var (key, value) = headers.GetStringEntry(i);
            if (key.Equals("Content-Type", StringComparison.OrdinalIgnoreCase)) contentType = value;
        }
        var input = request.GetBody();
        using var empty = new MemoryStream();
        await using var stream = input?.AsStream() ?? empty;
        var result = await NativeContract.Execute(method, path, contentType, stream);
        var status = result.Status switch
        {
            200 => ResponseStatus.Ok,
            400 => ResponseStatus.BadRequest,
            415 => ResponseStatus.UnsupportedMediaType,
            _ => ResponseStatus.NotFound
        };
        return request.Respond().Status(status)
            .Content(Encoding.UTF8.GetString(result.Body), result.Json ? new ContentType("application/json") : ContentType.TextPlain)
            .Build();
    }
}
