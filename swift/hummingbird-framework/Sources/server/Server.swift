import Foundation
import Hummingbird
import HTTPTypes
import NIOCore
import Logging

func response(_ reply: Reply) -> Response {
    var headers = HTTPFields()
    if reply.json { headers[.contentType] = "application/json" }
    return Response(status: .init(code: reply.status), headers: headers,
                    body: .init(byteBuffer: ByteBuffer(bytes: reply.body)))
}
@main
struct Server {
    static func main() async throws {
        LoggingSystem.bootstrap { _ in SwiftLogNoOpLogHandler() }
        let router = Router()
        router.get("/") { _, _ in response(.empty) }
        router.get("/user/:id") { _, context in
            response(Contract.run("user", id: context.parameters.get("id") ?? ""))
        }
        router.post("/user") { _, _ in response(.empty) }
        router.get("/serialization") { request, _ in
            response(Contract.run("serialization", target: request.uri.string))
        }
        for route in ["deserialization", "upload"] {
            router.post("/\(route)") { request, _ in
                var body = Data()
                for try await chunk in request.body { body.append(contentsOf: chunk.readableBytesView) }
                return response(Contract.run(route, target: request.uri.string,
                    contentType: request.headers[.contentType], body: body))
            }
        }
        let app = Application(router: router, configuration: .init(address: .hostname("0.0.0.0", port: 3000)))
        try await app.run()
    }
}
