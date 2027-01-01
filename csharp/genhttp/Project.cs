using GenHTTP.Api.Content;
using GenHTTP.Api.Protocol;

using GenHTTP.Modules.Conversion;
using GenHTTP.Modules.Conversion.Serializers.Json;
using GenHTTP.Modules.IO;
using GenHTTP.Modules.Layouting;
using GenHTTP.Modules.Webservices;

using web.Services;

namespace web;

public static class Project
{

    public static IHandlerBuilder Create()
    {
        var json = Serialization.Empty()
                                .Default(ContentType.ApplicationJson)
                                .Add(ContentType.ApplicationJson, new JsonFormat(ModelContext.Default.Options));

        return Layout.Create()
                     .Index(Content.From(Resource.FromString(string.Empty)))
                     .AddService<UserService>("user", serializers: json)
                     .AddService<SerializationService>("serialization", serializers: json)
                     .AddService<DeserializationService>("deserialization", serializers: json)
                     .AddService<UploadService>("upload", serializers: json);
    }

}
