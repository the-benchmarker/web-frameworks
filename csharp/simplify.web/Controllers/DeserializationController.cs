using Simplify.Web;
using Simplify.Web.Attributes;

namespace web.Controllers;

[Post("/deserialization")]
public class DeserializationController : Controller2
{
    public ControllerResponse Invoke() => new ContractResult(Contract.Deserialize);
}
