import Configuration
import Crypto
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
        let id: Int
    }
    let items: [Item]
}

@CommonSerializable
struct JSONDeserializationOutput {
    let count: Int
    let checksum: Int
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
        guard id.count == 8 else { throw HTTPError(.badRequest)}
        guard id.first(where: {!$0.isNumber}) == nil else { throw HTTPError(.badRequest)}
        let buffer = try JSONSerializer().serializeToByteBuffer(DynamicRouteOutput(id: id))
        return Response(status: .ok, body: .init(byteBuffer: buffer))
    }
    // 3. Method dispatch
    router.post("/") { _, _ in
        return Response(status: .ok)
    }
    // 4. JSON Serialization
    router.get("/serialization") { request, _ in
        let seeds = request.uri.queryParameters.getAll("seed")
        guard seeds.count == 1 else { throw HTTPError(.badRequest) }
        let array = Array(repeating: JSONSerializationOutput(seed: seeds.first!), count: 100)
        let buffer = try JSONSerializer().serializeToByteBuffer(array)
        return Response(status: .ok, body: .init(byteBuffer: buffer))
    }
    // 5. JSON Deserialization
    router.post("/deserialization") { request, _ in
        guard let mediaType = request.headers[.contentType].flatMap({ MediaType(from: $0) }) else {
            throw HTTPError(.unsupportedMediaType)
        }
        guard mediaType.subType.contains("json") else { throw HTTPError(.unsupportedMediaType) }
        guard request.uri.query == nil else { throw HTTPError(.badRequest) }
        let body = try await request.body.collect(upTo: .max)
        do {
            let items = try JSONDeserializer().deserialize(JSONDeserializationInput.self, from: body.readableBytesSpan)
            let output = JSONDeserializationOutput(count: items.items.count, checksum: items.items.reduce(0){ $0 + $1.id })
            let buffer = try JSONSerializer().serializeToByteBuffer(output)
            return Response(status: .ok, body: .init(byteBuffer: buffer)) 
        } catch {
            throw HTTPError(.badRequest)
        }
    }
    // 6. Multipart upload
    router.post("/upload") { request, _ in
        guard let mediaType = request.headers[.contentType].flatMap({ MediaType(from: $0) }) else {
            throw HTTPError(.unsupportedMediaType)
        }
        guard mediaType.isType(.multipartForm) else { throw HTTPError(.unsupportedMediaType) }
        guard let parameter = mediaType.parameter else { throw HTTPError(.unsupportedMediaType) }
        guard parameter.name == "boundary" else { throw HTTPError(.unsupportedMediaType) }

        let multipart = StreamingMultipartParserAsyncSequence(boundary: parameter.value, buffer: request.body.map { $0.readableBytesView })
        var multipartIterator = multipart.makeAsyncIterator()

        var sha256 = SHA256()
        var readingFile = false
        var firstByte: UInt8? = nil
        var lastByte: UInt8? = nil

        while let part = try await multipartIterator.next() {
            switch part {
            case .headerFields(let headers):
                guard let contentDisposition = try? headers[.contentDisposition].map({ try ContentDisposition(from: $0) }) else {
                    throw HTTPError(.badRequest)
                }
                if contentDisposition.name == "file", contentDisposition.dispositionType == .formData {
                    readingFile = true
                }
            case .bodyChunk(let chunk):
                if readingFile == true {
                    if firstByte == nil {
                        firstByte = chunk.first
                    }
                    if let last = chunk.last {
                        lastByte = last
                    }
                    chunk.withBytes { bytes in
                        sha256.update(bytes: bytes)
                    }
                }
            case .boundary(let end):
                if end {
                    readingFile = false
                }
            }
        }
        if let firstByte, let lastByte {
            let output = MultipartUploadOutput(firstByte: firstByte, lastByte: lastByte, checksum: sha256.finalize().description)
            let buffer = try JSONSerializer().serializeToByteBuffer(output)
            return Response(status: .ok, body: .init(byteBuffer: buffer))
        } else {
            let output = MultipartUploadOutput(firstByte: nil, lastByte: nil, checksum: "")
            let buffer = try JSONSerializer().serializeToByteBuffer(output)
            return Response(status: .ok, body: .init(byteBuffer: buffer))
        }
    }
    return router
}

extension JSONSerializer {
    func serializeToByteBuffer<Object: CommonSerializable>(_ object: Object) throws -> ByteBuffer {
        try JSONSerializer().serialize(object) { span in
            var buffer = ByteBuffer()
            buffer.writeBytes(span)
            return buffer
        }
    }
}