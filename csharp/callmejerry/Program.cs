using CallMeJerry;

var app = new JerryServer();
static void Handle(Context ctx)
{
    var method = ctx.Method.ToString().ToUpperInvariant();
    var target = System.Text.Encoding.UTF8.GetString(ctx.Path);
    var query = System.Text.Encoding.UTF8.GetString(ctx.Query);
    if (query.Length > 0) target += "?" + query;
    ctx.TryGetHeader("Content-Type"u8, out var header);
    using var body = new MemoryStream(ctx.Body.ToArray(), writable: false);
    var result = NativeContract.Execute(method, target, System.Text.Encoding.UTF8.GetString(header), body).GetAwaiter().GetResult();
    ctx.Status = result.Status;
    if (result.Json) ctx.SetContentType("application/json"u8);
    ctx.Write(result.Body);
}
app.Get("/", Handle);
app.Get("/user/:id", Handle);
app.Post("/user", Handle);
app.Get("/serialization", Handle);
app.Post("/deserialization", Handle);
app.Post("/upload", Handle);
app.Run(3000);
