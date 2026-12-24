using CodeBehind;
using Microsoft.AspNetCore.Http;

public partial class DefaultController : CodeBehindController
{
    public void PageLoad(HttpContext context) => Contract.Empty(context).GetAwaiter().GetResult();
}
