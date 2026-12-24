using EffinitiveFramework.Core;
using EffinitiveFramework.Core.Http;

var app = EffinitiveApp.Create().UsePort(3000).MapEndpoints().Build();
await app.RunAsync();

public static class Adapter
{
    public static async Task<RawResponse> Handle(HttpRequest request, CancellationToken cancellationToken)
    {
        var bytes = await request.ReadBodyAsync(cancellationToken);
        using var body = new MemoryStream(bytes.ToArray(), writable: false);
        var result = await NativeContract.Execute(request.Method, request.Path,
            request.Headers.GetValueOrDefault("Content-Type", ""), body);
        return new RawResponse { StatusCode = result.Status, Body = result.Body,
            ContentType = result.Json ? "application/json" : "text/plain" };
    }
}

public sealed class RootEndpoint : NoRequestAsyncEndpointBase<RawResponse>
{
    protected override string Method => "GET";
    protected override string Route => "/";
    public override Task<RawResponse> HandleAsync(CancellationToken cancellationToken = default)
        => Adapter.Handle(HttpContext!, cancellationToken);
}

public sealed class UserEndpoint : NoRequestAsyncEndpointBase<RawResponse>
{
    protected override string Method => "GET";
    protected override string Route => "/user/{id}";
    public override Task<RawResponse> HandleAsync(CancellationToken cancellationToken = default)
        => Adapter.Handle(HttpContext!, cancellationToken);
}

public sealed class CreateUserEndpoint : NoRequestAsyncEndpointBase<RawResponse>
{
    protected override string Method => "POST";
    protected override string Route => "/user";
    public override Task<RawResponse> HandleAsync(CancellationToken cancellationToken = default)
        => Adapter.Handle(HttpContext!, cancellationToken);
}

public sealed class SerializationEndpoint : NoRequestAsyncEndpointBase<RawResponse>
{
    protected override string Method => "GET";
    protected override string Route => "/serialization";
    public override Task<RawResponse> HandleAsync(CancellationToken cancellationToken = default)
        => Adapter.Handle(HttpContext!, cancellationToken);
}

public sealed class DeserializationEndpoint : NoRequestAsyncEndpointBase<RawResponse>
{
    protected override string Method => "POST";
    protected override string Route => "/deserialization";
    public override Task<RawResponse> HandleAsync(CancellationToken cancellationToken = default)
        => Adapter.Handle(HttpContext!, cancellationToken);
}

public sealed class UploadEndpoint : NoRequestAsyncEndpointBase<RawResponse>
{
    protected override string Method => "POST";
    protected override string Route => "/upload";
    public override Task<RawResponse> HandleAsync(CancellationToken cancellationToken = default)
        => Adapter.Handle(HttpContext!, cancellationToken);
}

