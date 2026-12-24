using CodeBehind;
using Microsoft.AspNetCore.Http;

public partial class user : CodeBehindController
{
    public void PageLoad(HttpContext context)
    {
        if (context.Request.Method == "POST")
            Contract.Empty(context).GetAwaiter().GetResult();
        else
        {
            var path = context.Request.Path.Value ?? "";
            context.Request.RouteValues["id"] = path.Length > 6 ? path[6..] : "";
            Contract.User(context).GetAwaiter().GetResult();
        }
    }
}
