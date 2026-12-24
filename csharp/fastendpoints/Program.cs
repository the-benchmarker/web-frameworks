using FastEndpoints;
var builder = WebApplication.CreateBuilder();
builder.WebHost.ConfigureKestrel(o => o.AddServerHeader = false);
builder.Logging.ClearProviders();
builder.Services.AddFastEndpoints();
var app = builder.Build();
app.UseFastEndpoints();
app.Run();

public class HomeEndpoint : EndpointWithoutRequest
{
    public override void Configure() { Get("/"); AllowAnonymous(); }
    public override Task HandleAsync(CancellationToken ct) => Contract.Empty(HttpContext);
}

public class UserEndpoint : EndpointWithoutRequest
{
    public override void Configure() { Get("/user/{id}"); AllowAnonymous(); }
    public override Task HandleAsync(CancellationToken ct) => Contract.User(HttpContext);
}

public class CreateEndpoint : EndpointWithoutRequest
{
    public override void Configure() { Post("/user"); AllowAnonymous(); }
    public override Task HandleAsync(CancellationToken ct) => Contract.Empty(HttpContext);
}

public class SerializeEndpoint : EndpointWithoutRequest
{
    public override void Configure() { Get("/serialization"); AllowAnonymous(); }
    public override Task HandleAsync(CancellationToken ct) => Contract.Serialize(HttpContext);
}

public class DeserializeEndpoint : EndpointWithoutRequest
{
    public override void Configure() { Post("/deserialization"); AllowAnonymous(); }
    public override Task HandleAsync(CancellationToken ct) => Contract.Deserialize(HttpContext);
}

public class UploadEndpoint : EndpointWithoutRequest
{
    public override void Configure() { Post("/upload"); AllowAnonymous(); }
    public override Task HandleAsync(CancellationToken ct) => Contract.Upload(HttpContext);
}
