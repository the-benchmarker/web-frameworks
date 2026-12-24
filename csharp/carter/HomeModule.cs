using Carter;
using Microsoft.AspNetCore.Builder;
using Microsoft.AspNetCore.Routing;

public class HomeModule : CarterModule
{
    public override void AddRoutes(IEndpointRouteBuilder app)
    {
        app.MapGet("/", Contract.Empty);
        app.MapGet("/serialization", Contract.Serialize);
        app.MapPost("/deserialization", Contract.Deserialize);
        app.MapPost("/upload", Contract.Upload);
    }
}
