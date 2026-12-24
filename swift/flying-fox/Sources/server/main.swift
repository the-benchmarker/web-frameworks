import FlyingFox
import Foundation

func response(_ reply: Reply) -> HTTPResponse {
    let headers: HTTPHeaders = reply.json ? [.contentType: "application/json"] : [:]
    return HTTPResponse(statusCode: HTTPStatusCode(reply.status, phrase: ""), headers: headers, body: reply.body)
}
let server = HTTPServer(port: 3000, logger: .disabled)
await server.appendRoute("GET /") { (_: HTTPRequest) in response(.empty) }
await server.appendRoute("GET /user/:id") { (id: String) in response(Contract.run("user", id: id)) }
await server.appendRoute("POST /user") { (_: HTTPRequest) in response(.empty) }
await server.appendRoute("GET /serialization") { (request: HTTPRequest) in
    let target = Contract.target(request.query.map { URLQueryItem(name: $0.name, value: $0.value) })
    return response(Contract.run("serialization", target: target))
}
for route in ["deserialization", "upload"] {
    await server.appendRoute("POST /\(route)") { (request: HTTPRequest) in
        let body = (try? await request.bodyData) ?? Data()
        let target = Contract.target(request.query.map { URLQueryItem(name: $0.name, value: $0.value) })
        return response(Contract.run(route, target: target, contentType: request.headers[.contentType], body: body))
    }
}
try await server.run()
