using Microsoft.AspNetCore.Mvc;

[ApiController]
public class Controller : ControllerBase
{
    [HttpGet("/")] public Task Index() => Contract.Empty(HttpContext);
    [HttpGet("/user/{id}")] public Task User() => Contract.User(HttpContext);
    [HttpPost("/user")] public Task Create() => Contract.Empty(HttpContext);
    [HttpGet("/serialization")] public Task Serialize() => Contract.Serialize(HttpContext);
    [HttpPost("/deserialization")] public Task Deserialize() => Contract.Deserialize(HttpContext);
    [HttpPost("/upload")] public Task Upload() => Contract.Upload(HttpContext);
}
