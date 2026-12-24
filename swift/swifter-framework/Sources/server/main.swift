import Foundation
import Swifter
import Dispatch

func response(_ reply: Reply) -> HttpResponse {
    if reply.status == 200 { return .ok(.data(reply.body, contentType: reply.json ? "application/json" : nil)) }
    return .raw(reply.status, "Error", nil, nil)
}
func target(_ request: HttpRequest) -> String {
    Contract.target(request.queryParams.map { URLQueryItem(name: $0.0, value: $0.1) })
}
let server = HttpServer()
server.GET["/"] = { _ in response(.empty) }
server.GET["/user/:id"] = { request in response(Contract.run("user", id: request.params[":id"] ?? "")) }
server.POST["/user"] = { _ in response(.empty) }
server.GET["/serialization"] = { request in response(Contract.run("serialization", target: target(request))) }
for route in ["deserialization", "upload"] {
    server.POST["/\(route)"] = { request in
        response(Contract.run(route, target: target(request), contentType: request.headers["content-type"], body: Data(request.body))
        )
    }
}
try server.start(3000, forceIPv4: true)
DispatchSemaphore(value: 0).wait()
