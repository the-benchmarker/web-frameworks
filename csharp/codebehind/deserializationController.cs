using CodeBehind;
using Microsoft.AspNetCore.Http;

public class deserialization : CodeBehindController
{
    public void PageLoad(HttpContext context) => Contract.Deserialize(context).GetAwaiter().GetResult();
}
