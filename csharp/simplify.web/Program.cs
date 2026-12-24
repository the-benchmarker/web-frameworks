using Simplify.Web;

var builder = WebApplication.CreateBuilder();
builder.WebHost.ConfigureKestrel(o => o.AddServerHeader = false);
builder.Logging.ClearProviders();
var app = builder.Build();
app.UseSimplifyWeb(true);
app.Run("http://0.0.0.0:3000");
