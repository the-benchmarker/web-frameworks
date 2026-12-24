using Microsoft.AspNetCore.Http;
using Simplify.Web;

public sealed class ContractResult(Func<HttpContext, Task> execute) : ControllerResponse
{
    public override async Task<ResponseBehavior> ExecuteAsync()
    {
        await execute(WebContext.Context);
        return ResponseBehavior.RawOutput;
    }
}
