import Foundation
import Kitura
import KituraNet

// KituraNet on Swift 5.10 rejects literal brackets in query strings before
// Kitura can route the request. Encode them without changing the path or body.
private final class NormalizedRequest: ServerRequest {
    private let original: ServerRequest
    private let target: String

    init(_ original: ServerRequest, target: String) {
        self.original = original
        self.target = target
    }

    var headers: HeadersContainer { original.headers }
    var urlString: String { target }
    var url: Data { Data(target.utf8) }
    var urlURL: URL { URL(string: "http://localhost" + target) ?? original.urlURL }
    var urlComponents: URLComponents { URLComponents(url: urlURL, resolvingAgainstBaseURL: false) ?? URLComponents() }
    var remoteAddress: String { original.remoteAddress }
    var httpVersionMajor: UInt16? { original.httpVersionMajor }
    var httpVersionMinor: UInt16? { original.httpVersionMinor }
    var method: String { original.method }
    func read(into data: inout Data) throws -> Int { try original.read(into: &data) }
    func readString() throws -> String? { try original.readString() }
    func readAllData(into data: inout Data) throws -> Int { try original.readAllData(into: &data) }
}

private final class QueryNormalizingDelegate: ServerDelegate {
    let router: Router
    init(_ router: Router) { self.router = router }

    func handle(request: ServerRequest, response: ServerResponse) {
        let target = String(decoding: request.url, as: UTF8.self)
        guard let question = target.firstIndex(of: "?") else {
            router.handle(request: request, response: response)
            return
        }
        let query = target[question...]
        guard query.contains("[") || query.contains("]") else {
            router.handle(request: request, response: response)
            return
        }
        let normalized = String(target[..<question]) + query.replacingOccurrences(of: "[", with: "%5B")
            .replacingOccurrences(of: "]", with: "%5D")
        router.handle(request: NormalizedRequest(request, target: normalized), response: response)
    }
}

// Keep Kitura's response handling here; Contract contains the scenario rules.
func send(_ reply: Reply, _ res: RouterResponse) throws {
    switch reply.status {
    case 400: _ = res.status(.badRequest)
    case 415: _ = res.status(.unsupportedMediaType)
    case 404: _ = res.status(.notFound)
    case 500: _ = res.status(.internalServerError)
    default: break
    }
    if reply.json { res.headers["Content-Type"] = "application/json" }
    _ = res.send(data: reply.body)
    try res.end()
}
let router = Router()
router.get("/") { _, res, next in try send(.empty, res); next() }
router.get("/user/:id") { req, res, next in
    try send(Contract.run("user", id: req.parameters["id"] ?? ""), res)
    next()
}
router.post("/user") { _, res, next in try send(.empty, res); next() }
router.get("/serialization") { req, res, next in
    try send(Contract.run("serialization", target: req.url), res)
    next()
}
for route in ["deserialization", "upload"] {
    router.post("/\(route)") { req, res, next in
        var body = Data()
        _ = try req.read(into: &body)
        try send(Contract.run(route, target: req.url, contentType: req.headers["Content-Type"], body: body), res)
        next()
    }
}
// Leave room for multipart framing around the benchmark's 256 KiB upload.
let serverOptions = ServerOptions(requestSizeLimit: 1_048_576, connectionLimit: 128)
private let delegate = QueryNormalizingDelegate(router)
Kitura.addHTTPServer(onPort: 3000, with: delegate, options: serverOptions)
Kitura.run()
