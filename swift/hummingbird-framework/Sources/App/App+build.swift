import Configuration
import Crypto
import Foundation
import Hummingbird
import Logging
import MultipartKit
import Serialization
import SerializationJSON

// Request context used by application
typealias AppRequestContext = BasicRequestContext

///  Build application
/// - Parameter reader: configuration reader
func buildApplication(reader: ConfigReader) async throws -> some ApplicationProtocol {
    let logger = {
        var logger = Logger(label: "hummingbird-framework")
        logger.logLevel = reader.string(forKey: "log.level", as: Logger.Level.self, default: .info)
        return logger
    }()
    let router = try buildRouter()
    let app = Application(
        router: router,
        configuration: ApplicationConfiguration(reader: reader.scoped(to: "http")),
        logger: logger
    )
    return app
}

@CommonSerializable
struct DynamicRouteOutput {
    let id: String
}

@CommonSerializable
struct JSONSerializationOutput {
    let seed: String
}

@CommonDeserializable
struct JSONDeserializationInput {
    @CommonDeserializable
    struct Item {
        let id: UInt
    }
    let items: [Item]
}

@CommonSerializable
struct JSONDeserializationOutput {
    let count: Int
    let checksum: UInt
}

@CommonSerializable
struct MultipartUploadOutput {
    @SerializedName("first_byte") let firstByte: UInt8?
    @SerializedName("last_byte") let lastByte: UInt8?
    let checksum: String
}


/// Build router
func buildRouter() throws -> Router<AppRequestContext> {
    let router = Router(context: AppRequestContext.self)
    // 1. Static routing
    router.get("/") { _, _ in
        return Response(status: .ok)
    }
    // 2. Dynamic routing
    router.get("/user/{id}") { request, context in
        let id = try context.parameters.require("id")
        guard let percentDecodedID = id.removingPercentEncoding else { throw HTTPError(.badRequest)}
        guard percentDecodedID.count == 8 else { throw HTTPError(.badRequest)}
        guard percentDecodedID.first(where: {$0 < "0" || $0 > "9"}) == nil else { throw HTTPError(.badRequest)}
        return try JSONSerializer().serializeResponse(DynamicRouteOutput(id: percentDecodedID))
    }
    // 3. Method dispatch
    router.post("/user") { _, _ in
        return Response(status: .ok)
    }
    // 4. JSON Serialization
    router.get("/serialization") { request, _ in
        let queryParameters = request.uri.queryParameters
        guard queryParameters.count == 1 else { throw HTTPError(.badRequest) }
        let seed = try queryParameters.require("seed")
        guard seed.count == 8 else { throw HTTPError(.badRequest) }
        guard seed.first(where:  {$0 < "a" || $0 > "z"}) == nil else { throw HTTPError(.badRequest)}
        let array = Array(repeating: JSONSerializationOutput(seed: seed), count: 100)
        return try JSONSerializer().serializeResponse(array)
    }
    // 5. JSON Deserialization
    router.post("/deserialization") { request, _ in
        // Temporary code until we fix issue with media type parsing
        guard let contentType = request.headers[.contentType] else { throw HTTPError(.unsupportedMediaType) }
        guard let slash = contentType.firstIndex(of: "/") else { throw HTTPError(.unsupportedMediaType) }
        let subTypeStart = contentType.index(after: slash)
        let subTypeEnd = contentType[subTypeStart...].firstIndex(of: ";") ?? contentType.endIndex
        guard contentType[subTypeStart..<subTypeEnd] == "json" || 
            contentType[subTypeStart..<subTypeEnd].hasSuffix("+json") || 
            contentType == "text/x-json" || 
            contentType[subTypeStart..<subTypeEnd] == "jsonrequest" else { 
                throw HTTPError(.unsupportedMediaType) 
            }
        /*guard let mediaType = request.headers[.contentType].flatMap({ MediaType(from: $0) }) else {
            throw HTTPError(.unsupportedMediaType)
        }
        guard mediaType.subType.contains("json") else { throw HTTPError(.unsupportedMediaType) }*/
        guard request.uri.query == nil else { throw HTTPError(.badRequest) }
        let body = try await request.body.collect(upTo: .max)
        do {
            let items = try JSONDeserializer().deserialize(JSONDeserializationInput.self, from: body.readableBytesSpan)
            guard items.items.count == 100 else { throw HTTPError(.badRequest) }
            guard items.items.first(where: { $0.id > 1000000 }) == nil else { throw HTTPError(.badRequest) }
            let output = JSONDeserializationOutput(count: items.items.count, checksum: items.items.reduce(UInt(0)){ $0 + $1.id })
            return try JSONSerializer().serializeResponse(output)
        } catch {
            throw HTTPError(.badRequest)
        }
    }
    // 6. Multipart upload
    router.post("/upload") { request, context in
        guard let mediaType = request.headers[.contentType].flatMap({ MediaType(from: $0) }) else {
            throw HTTPError(.unsupportedMediaType)
        }
        guard mediaType.isType(.multipartForm) else { throw HTTPError(.unsupportedMediaType) }
        guard let parameter = mediaType.parameter else { throw HTTPError(.badRequest) }
        guard parameter.name == "boundary" else { throw HTTPError(.badRequest) }
        guard parameter.value.count > 0, parameter.value.isValidBoundary else { throw HTTPError(.badRequest) }
        let multipart = StreamingMultipartParserAsyncSequence(boundary: parameter.value, buffer: request.body.map { $0.readableBytesView })
        var multipartIterator = multipart.makeAsyncIterator()

        do {
            while let part = try await multipartIterator.next() {
                if case .headerFields(let headers) = part {
                    guard let contentDisposition = try? headers[.contentDisposition].map({ try ContentDisposition(from: $0) }) else {
                        throw HTTPError(.badRequest)
                    }
                    if contentDisposition.name == "file", contentDisposition.filename != nil, contentDisposition.filename != "" {
                        var firstByte: UInt8?
                        var lastByte: UInt8?
                        var sha256 = SHA256()
                        while let part = try await multipartIterator.next() {
                            switch part {
                            case .bodyChunk(let chunk):
                                if firstByte == nil {
                                    firstByte = chunk.first
                                }
                                if let last = chunk.last {
                                    lastByte = last
                                }
                                chunk.withBytes { bytes in
                                    sha256.update(bytes: bytes)
                                }
                            case .boundary:
                                let checksum = sha256.finalize().withUnsafeBytes { bytes in
                                    bytes.hexDigest()
                                }
                                let output = MultipartUploadOutput(firstByte: firstByte, lastByte: lastByte, checksum: checksum)
                                return try JSONSerializer().serializeResponse(output)

                            case .headerFields:
                                throw HTTPError(.badRequest)
                            }
                        }
                        throw HTTPError(.badRequest)
                    }
                }
            }
        } catch {
            throw HTTPError(.badRequest)
        }
        throw HTTPError(.badRequest)
    }
    return router
}

extension JSONSerializer {
    func serializeResponse<Object: CommonSerializable>(_ object: Object) throws -> Response {
        let buffer = try JSONSerializer().serialize(object) { span in
            var buffer = ByteBuffer()
            buffer.writeBytes(span)
            return buffer
        }
        return Response(
            status: .ok, 
            headers: [.contentType: "application/json", .contentLength: String(describing: buffer.readableBytes)], 
            body: .init(byteBuffer: buffer)
        )
    }
}

extension String {
    var isValidBoundary: Bool {
        self.utf8.first { !$0.isValidBoundaryCharacter } == nil
    }
}

extension UInt8 {
    var isValidBoundaryCharacter: Bool {
        switch self {
        case UInt8(ascii: "A")...UInt8(ascii: "Z"):
            true
        case UInt8(ascii: "a")...UInt8(ascii: "z"):
            true
        case UInt8(ascii: "0")...UInt8(ascii: "9"):
            true
        case UInt8(ascii: "'"), UInt8(ascii: "("), UInt8(ascii: ")"), UInt8(ascii: "+"), UInt8(ascii: "_"), UInt8(ascii: "'"):
            true
        case UInt8(ascii: "-"), UInt8(ascii: "."), UInt8(ascii: "/"), UInt8(ascii: ":"), UInt8(ascii: "="), UInt8(ascii: "?"):
            true
        default:
            false
        }
    }
}