using GenHTTP.Api.Content;
using GenHTTP.Api.Protocol;

using GenHTTP.Modules.Reflection;
using GenHTTP.Modules.Webservices;

namespace web.Services;

public sealed class UserService
{

    [ResourceMethod(":id")]
    public User Get(string id)
    {
        if (id.Length != 8 || id.AsSpan().ContainsAnyExceptInRange('0', '9'))
        {
            throw new ProviderException(ResponseStatus.BadRequest, "The ID must consist of eight digits");
        }

        return new User(id);
    }

    [ResourceMethod(Method.Post)]
    public string Create() => string.Empty;

}
