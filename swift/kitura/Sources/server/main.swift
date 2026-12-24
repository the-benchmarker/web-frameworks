import Foundation
import Kitura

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
Kitura.addHTTPServer(onPort: 3000, with: router)
Kitura.run()
