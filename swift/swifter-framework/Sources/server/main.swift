import Dispatch
import Foundation
import Swifter

private func response(for reply: Reply) -> HttpResponse {
    guard reply.status == 200 else {
        return .raw(reply.status, "Error", nil, nil)
    }
    return .ok(.data(reply.body, contentType: reply.contentType))
}

private func target(for request: HttpRequest) -> String {
    Contract.target(request.queryParams.map { URLQueryItem(name: $0.0, value: $0.1) })
}

private let server = HttpServer()

server.GET["/"] = { _ in response(for: .empty) }
server.GET["/user/:id"] = { request in
    response(for: Contract.user(id: request.params[":id"] ?? ""))
}
server.POST["/user"] = { _ in response(for: .empty) }
server.GET["/serialization"] = { request in
    response(for: Contract.serialization(target: target(for: request)))
}
server.POST["/deserialization"] = { request in
    response(for: Contract.deserialization(
        target: target(for: request),
        contentType: request.headers["content-type"],
        body: Data(request.body)
    ))
}
server.POST["/upload"] = { request in
    response(for: Contract.upload(
        contentType: request.headers["content-type"],
        body: Data(request.body)
    ))
}

try server.start(3000, forceIPv4: true)
DispatchSemaphore(value: 0).wait()
