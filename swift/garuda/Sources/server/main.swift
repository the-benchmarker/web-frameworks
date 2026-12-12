import Garuda
import GarudaUploads

#if canImport(Glibc)
import Glibc
#else
import Darwin
#endif

// MARK: - Helpers

@inline(__always)
private func hexValue(_ b: UInt8) -> UInt8? {
    switch b {
    case 0x30...0x39: return b &- 0x30
    case 0x41...0x46: return b &- 0x41 &+ 10
    case 0x61...0x66: return b &- 0x61 &+ 10
    default: return nil
    }
}

/// Percent-decodes `bytes` into a UTF-8 `String` (with optional `+` -> space for
/// query strings), returning `nil` on malformed percent-escapes or invalid UTF-8.
private func percentDecode(_ bytes: Span<UInt8>, plusAsSpace: Bool = false) -> String? {
    var out: [UInt8] = []
    out.reserveCapacity(bytes.count)
    var i = 0
    while i < bytes.count {
        let b = bytes[i]
        if b == 0x25 { // '%'
            guard i + 2 < bytes.count,
                  let hi = hexValue(bytes[i + 1]),
                  let lo = hexValue(bytes[i + 2]) else {
                return nil
            }
            out.append((hi << 4) | lo)
            i += 3
        } else if plusAsSpace && b == 0x2B { // '+'
            out.append(0x20)
            i += 1
        } else {
            out.append(b)
            i += 1
        }
    }
    return String(validating: out, as: UTF8.self)
}

@inline(__always)
private func isEightASCIIDigits(_ s: String) -> Bool {
    let utf8 = s.utf8
    guard utf8.count == 8 else { return false }
    for b in utf8 {
        if b < 0x30 || b > 0x39 { return false }
    }
    return true
}

/// Parses the raw query string for `/serialization`: requires exactly one
/// parameter named `seed` (after percent-decoding) whose decoded value is
/// exactly eight lowercase ASCII letters.
private func parseSeedQuery(_ rawQuery: String) -> String? {
    let utf8 = Array(rawQuery.utf8)
    guard !utf8.isEmpty else { return nil }
    var eqIndex: Int? = nil
    for i in utf8.indices {
        let b = utf8[i]
        if b == 0x26 { return nil } // '&' -> more than one parameter
        if b == 0x3D && eqIndex == nil { eqIndex = i }
    }
    guard let eq = eqIndex else { return nil }
    let key = utf8[0..<eq].span
    let val = utf8[(eq + 1)..<utf8.count].span
    guard let decodedKey = percentDecode(key, plusAsSpace: true), decodedKey == "seed",
          let decodedVal = percentDecode(val, plusAsSpace: true) else {
        return nil
    }
    let valUTF8 = decodedVal.utf8
    guard valUTF8.count == 8 else { return nil }
    for b in valUTF8 {
        if b < 0x61 || b > 0x7A { return nil }
    }
    return decodedVal
}

/// Checks whether a `Content-Type` header names a JSON media type
/// (`application/json`, `*+json`, `text/x-json`, `application/jsonrequest`).
private func isJSONContentType(_ contentType: String?) -> Bool {
    guard let contentType, !contentType.isEmpty else { return false }
    let semi = contentType.firstIndex(of: ";") ?? contentType.endIndex
    let media = contentType[..<semi].trimmingCharacters(in: { $0 == " " || $0 == "\t" }).lowercased()
    if media == "application/json" || media == "text/x-json" || media == "application/jsonrequest" {
        return true
    }
    if media.hasSuffix("+json"), let slash = media.firstIndex(of: "/") {
        let typeLen = media.distance(from: media.startIndex, to: slash)
        let subLen = media.distance(from: media.index(after: slash), to: media.endIndex)
        return typeLen > 0 && subLen > 5
    }
    return false
}

extension Substring {
    func trimmingCharacters(in predicate: (Character) -> Bool) -> Substring {
        var s = self
        while let first = s.first, predicate(first) { s.removeFirst() }
        while let last = s.last, predicate(last) { s.removeLast() }
        return s
    }
}

private func hexDigest(_ bytes: [UInt8]) -> String {
    let hex: StaticString = "0123456789abcdef"
    return String(unsafeUninitializedCapacity: bytes.count * 2) { out in
        for (i, byte) in bytes.enumerated() {
            out[2 * i] = hex.utf8Start[Int(byte >> 4)]
            out[2 * i + 1] = hex.utf8Start[Int(byte & 0x0F)]
        }
        return bytes.count * 2
    }
}

// MARK: - JSON Types

private struct UserResponse: Encodable, JSONWritable {
    let id: String

    func write(json output: inout JSONOutput) {
        output.beginObject()
        output.key("id")
        output.write(id)
        output.endObject()
    }
}

private struct SerializationResponse: Encodable, JSONWritable {
    let seed: String

    func write(json output: inout JSONOutput) {
        output.beginArray()
        for _ in 0..<100 {
            output.element()
            output.beginObject()
            output.key("seed")
            output.write(seed)
            output.endObject()
        }
        output.endArray()
    }
}

private struct DeserializationResponse: Encodable, JSONWritable {
    let count: Int
    let checksum: Int

    func write(json output: inout JSONOutput) {
        output.beginObject()
        output.key("count")
        output.write(count)
        output.key("checksum")
        output.write(checksum)
        output.endObject()
    }
}

private struct UploadResponse: Encodable, JSONWritable {
    let firstByte: Int?
    let lastByte: Int?
    let checksum: String

    enum CodingKeys: String, CodingKey {
        case firstByte = "first_byte"
        case lastByte = "last_byte"
        case checksum
    }

    func write(json output: inout JSONOutput) {
        output.beginObject()
        output.key("first_byte")
        if let firstByte { output.write(firstByte) } else { output.writeNull() }
        output.key("last_byte")
        if let lastByte { output.write(lastByte) } else { output.writeNull() }
        output.key("checksum")
        output.write(checksum)
        output.endObject()
    }
}

/// Single-pass strict JSON decoder for `POST /deserialization` directly over
/// the borrowed request body bytes.
private struct DeserializationSummary: JSONReadable {
    let checksum: Int

    init(json reader: inout JSONReader) throws {
        try reader.beginObject()
        var seenItems = false
        var total = 0
        while let key = try reader.nextKey() {
            if key.matches("items") {
                seenItems = true
                try reader.beginArray()
                var itemCount = 0
                while try reader.nextElement() {
                    itemCount += 1
                    guard itemCount <= 100 else {
                        throw JSONError.invalidValue(path: "items", reason: "too many items")
                    }
                    try reader.beginObject()
                    var seenID = false
                    var itemID = 0
                    while let field = try reader.nextKey() {
                        if field.matches("id") {
                            seenID = true
                            itemID = try Self.readIntegralID(from: &reader)
                        } else {
                            try reader.skipValue()
                        }
                    }
                    guard seenID else {
                        throw JSONError.missingKey(path: "id")
                    }
                    total += itemID
                }
                guard itemCount == 100 else {
                    throw JSONError.invalidValue(path: "items", reason: "expected 100 items")
                }
            } else {
                try reader.skipValue()
            }
        }
        guard seenItems else {
            throw JSONError.missingKey(path: "items")
        }
        self.checksum = total
    }

    private static func readIntegralID(from reader: inout JSONReader) throws -> Int {
        let saved = reader.index
        if let v = try? reader.integer(Int.self) {
            guard v >= 0 && v <= 1_000_000 else {
                throw JSONError.numberOutOfRange(path: "id")
            }
            return v
        }
        // Fall back to Double for integral floats/exponents such as 2.0 or 2e0.
        reader.index = saved
        let d = try reader.double()
        guard d.isFinite && d.rounded(.towardZero) == d && d >= 0 && d <= 1_000_000 else {
            throw JSONError.numberOutOfRange(path: "id")
        }
        return Int(d)
    }
}

// MARK: - Routes

let app = Application()

app.get("/") { _, response in
    response.send(status: 200)
}

app.get("/user/:id") { request, response in
    let decoded: String? = request.withParameter(0) { percentDecode($0) }
    guard let id = decoded, isEightASCIIDigits(id) else {
        response.send(status: 400)
        return
    }
    try? response.send(status: 200, json: UserResponse(id: id))
}

app.post("/user") { _, response in
    response.send(status: 200)
}

app.get("/serialization") { request, response in
    guard let seed = parseSeedQuery(request.query) else {
        response.send(status: 400)
        return
    }
    try? response.send(status: 200, json: SerializationResponse(seed: seed))
}

app.post("/deserialization") { request, response in
    guard isJSONContentType(request.header("content-type")) else {
        response.send(status: 415)
        return
    }
    guard request.query.isEmpty else {
        response.send(status: 400)
        return
    }
    let summary: DeserializationSummary
    do {
        summary = try request.withBody { body in
            try JSONReader.decode(DeserializationSummary.self, from: body)
        }
    } catch {
        response.send(status: 400)
        return
    }
    try? response.send(status: 200, json: DeserializationResponse(count: 100, checksum: summary.checksum))
}

app.post("/upload") { (form: Multipart) -> JSON<UploadResponse> in
    var selected: MultipartPart? = nil
    for part in form.all("file") {
        guard let filename = part.filename else {
            throw HTTPError.badRequest
        }
        if filename.isEmpty {
            continue
        }
        guard selected == nil else {
            throw HTTPError.badRequest
        }
        selected = part
    }
    guard let file = selected else {
        throw HTTPError.badRequest
    }
    let bytes = file.bytes
    let firstByte = bytes.first.map(Int.init)
    let lastByte = bytes.last.map(Int.init)
    let checksum = hexDigest(Digest.sha256(bytes))
    return JSON(UploadResponse(firstByte: firstByte, lastByte: lastByte, checksum: checksum))
}

func environment(_ name: String, _ fallback: String) -> String {
    guard let value = getenv(name), let string = String(validatingCString: value),
          !string.isEmpty else { return fallback }
    return string
}

app.run(arguments: [
    CommandLine.arguments[0],
    "--host", environment("SERVER_HOSTNAME", "0.0.0.0"),
    "--port", environment("SERVER_PORT", "3000"),
    "--log-level", "silent",
])
