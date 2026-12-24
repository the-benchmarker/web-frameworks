using CodeBehind;
using Microsoft.AspNetCore.Http;

public class upload : CodeBehindController
{
    public void PageLoad(HttpContext context) => Contract.Upload(context).GetAwaiter().GetResult();
}
