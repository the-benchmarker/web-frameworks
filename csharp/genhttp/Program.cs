using GenHTTP.Engine.Internal;

using Microsoft.Extensions.Logging.Abstractions;

using web;

return await Host.Create()
                 .Handler(Project.Create())
                 .Logging(NullLoggerFactory.Instance, false)
                 .Port(3000)
                 .RunAsync();
