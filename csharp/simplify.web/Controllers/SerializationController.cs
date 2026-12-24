using Simplify.Web;
using Simplify.Web.Attributes;

namespace web.Controllers;

[Get("/serialization")]
public class SerializationController : Controller2
{
    public ControllerResponse Invoke() => new ContractResult(Contract.Serialize);
}
