using Simplify.Web;
using Simplify.Web.Attributes;

namespace web.Controllers;

[Post("/upload")]
public class UploadController : Controller2
{
    public ControllerResponse Invoke() => new ContractResult(Contract.Upload);
}
