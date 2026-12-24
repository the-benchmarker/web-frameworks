using CodeBehind;
using Microsoft.AspNetCore.Http;

public class serialization : CodeBehindController
{
    public void PageLoad(HttpContext context) => Contract.Serialize(context).GetAwaiter().GetResult();
}
