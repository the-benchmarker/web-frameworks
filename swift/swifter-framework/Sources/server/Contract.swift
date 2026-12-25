import Crypto
import Foundation

struct Reply {
    let status: Int
    let body: Data
    let contentType: String?

    static let empty = Reply(status: 200, body: Data(), contentType: nil)

    static func error(_ status: Int) -> Reply {
        Reply(status: status, body: Data(), contentType: nil)
    }

    static func json<Value: Encodable>(_ value: Value) -> Reply {
        do {
            let encoder = JSONEncoder()
            encoder.outputFormatting = [.sortedKeys]
            return Reply(status: 200, body: try encoder.encode(value), contentType: "application/json")
        } catch {
            return .error(500)
        }
    }
}

private struct UserResponse: Encodable {
    let id: String
}

private struct SeedResponse: Encodable {
    let seed: String
}

private struct DeserializationResponse: Encodable {
    let count: Int
    let checksum: Int
}

private struct UploadResponse: Encodable {
    let firstByte: Int?
    let lastByte: Int?
    let checksum: String

    enum CodingKeys: String, CodingKey {
        case firstByte = "first_byte"
        case lastByte = "last_byte"
        case checksum
    }

    func encode(to encoder: Encoder) throws {
        var container = encoder.container(keyedBy: CodingKeys.self)
        try container.encode(firstByte, forKey: .firstByte)
        try container.encode(lastByte, forKey: .lastByte)
        try container.encode(checksum, forKey: .checksum)
    }
}

private struct DeserializationRequest: Decodable {
    let items: [DeserializationItem]
}

private struct DeserializationItem: Decodable {
    let id: IntegralID
}

private struct IntegralID: Decodable {
    let value: Int

    init(from decoder: Decoder) throws {
        let container = try decoder.singleValueContainer()

        // Accept both integer JSON values and integral decimal/exponent values.
        if let integer = try? container.decode(Int.self) {
            guard (0...1_000_000).contains(integer) else {
                throw DecodingError.dataCorruptedError(
                    in: container,
                    debugDescription: "id must be between 0 and 1000000"
                )
            }
            value = integer
            return
        }

        let number = try container.decode(Double.self)
        guard number.isFinite,
              number.rounded(.towardZero) == number,
              number >= 0,
              number <= 1_000_000 else {
            throw DecodingError.dataCorruptedError(
                in: container,
                debugDescription: "id must be an integral number between 0 and 1000000"
            )
        }
        value = Int(number)
    }
}

private struct ParameterizedHeader {
    let value: String
    let parameters: [String: [String]]
}

// Scenario rules are separate from Swifter's routing and response adapters.
enum Contract {
    static func target(_ items: [URLQueryItem]) -> String {
        var components = URLComponents()
        components.path = "/"
        components.queryItems = items
        return components.string ?? "/"
    }

    static func user(id encodedID: String) -> Reply {
        // Validate decoded ASCII bytes while retaining leading zeroes in the ID.
        guard let id = encodedID.removingPercentEncoding,
              id.utf8.count == 8,
              id.utf8.allSatisfy({ (0x30...0x39).contains($0) }) else {
            return .error(400)
        }
        return .json(UserResponse(id: id))
    }

    static func serialization(target: String) -> Reply {
        guard let items = queryItems(in: target),
              items.count == 1,
              items[0].name == "seed",
              let seed = items[0].value,
              seed.utf8.count == 8,
              seed.utf8.allSatisfy({ (0x61...0x7A).contains($0) }) else {
            return .error(400)
        }

        return .json(Array(repeating: SeedResponse(seed: seed), count: 100))
    }

    static func deserialization(target: String, contentType: String?, body: Data) -> Reply {
        // The scenario requires unsupported media types to return 415 before parsing.
        guard isJSONMediaType(contentType) else {
            return .error(415)
        }
        guard let items = queryItems(in: target), items.isEmpty else {
            return .error(400)
        }

        do {
            let request = try JSONDecoder().decode(DeserializationRequest.self, from: body)
            guard request.items.count == 100 else {
                return .error(400)
            }
            let checksum = request.items.reduce(0) { $0 + $1.id.value }
            return .json(DeserializationResponse(count: request.items.count, checksum: checksum))
        } catch {
            return .error(400)
        }
    }

    static func upload(contentType: String?, body: Data) -> Reply {
        guard let contentType, let mediaType = rawMediaType(contentType),
              mediaType.caseInsensitiveCompare("multipart/form-data") == .orderedSame else {
            return .error(415)
        }

        guard let parsedHeader = parseParameterizedHeader(contentType),
              let boundaries = parsedHeader.parameters["boundary"],
              boundaries.count == 1,
              let boundary = boundaries.first,
              isValidMultipartBoundary(boundary),
              let file = uploadedFile(in: body, boundary: boundary) else {
            return .error(400)
        }

        let digest = SHA256.hash(data: file)
        let response = UploadResponse(
            firstByte: file.first.map(Int.init),
            lastByte: file.last.map(Int.init),
            checksum: hexadecimal(digest)
        )
        return .json(response)
    }

    private static func queryItems(in target: String) -> [URLQueryItem]? {
        guard let components = URLComponents(string: target) else {
            return nil
        }

        // Swifter 1.5 percent-encodes the request target before URLComponents parses it.
        // Decode these parameter values once more to restore the request's original spelling.
        var decodedItems: [URLQueryItem] = []
        for item in components.queryItems ?? [] {
            guard let name = item.name.removingPercentEncoding else {
                return nil
            }
            let value: String?
            if let encodedValue = item.value {
                guard let decodedValue = encodedValue.removingPercentEncoding else {
                    return nil
                }
                value = decodedValue
            } else {
                value = nil
            }
            decodedItems.append(URLQueryItem(name: name, value: value))
        }
        return decodedItems
    }

    private static func isJSONMediaType(_ header: String?) -> Bool {
        guard let header, let mediaType = rawMediaType(header),
              let slash = mediaType.firstIndex(of: "/"),
              mediaType[mediaType.index(after: slash)...].firstIndex(of: "/") == nil else {
            return false
        }

        let type = String(mediaType[..<slash]).lowercased()
        let subtype = String(mediaType[mediaType.index(after: slash)...]).lowercased()
        guard !type.isEmpty,
              !subtype.isEmpty,
              type.utf8.allSatisfy(isTokenByte),
              subtype.utf8.allSatisfy(isTokenByte) else {
            return false
        }

        return (type == "application" && subtype == "json")
            || (type == "text" && subtype == "x-json")
            || (type == "application" && subtype == "jsonrequest")
            || (subtype.hasSuffix("+json") && subtype.utf8.count > 5)
    }

    private static func rawMediaType(_ header: String) -> String? {
        let mediaType = header.split(separator: ";", maxSplits: 1, omittingEmptySubsequences: false)
            .first?
            .trimmingCharacters(in: .whitespacesAndNewlines)
            .lowercased()
        guard let mediaType, !mediaType.isEmpty else {
            return nil
        }
        return mediaType
    }

    private static func isTokenByte(_ byte: UInt8) -> Bool {
        switch byte {
        case 0x30...0x39, 0x41...0x5A, 0x61...0x7A,
             0x21, 0x23, 0x24, 0x25, 0x26, 0x27, 0x2A, 0x2B, 0x2D, 0x2E,
             0x5E, 0x5F, 0x60, 0x7C, 0x7E:
            return true
        default:
            return false
        }
    }

    private static func isValidMultipartBoundary(_ boundary: String) -> Bool {
        let bytes = boundary.utf8
        guard !bytes.isEmpty, bytes.count <= 70, bytes.last != 0x20 else {
            return false
        }

        return bytes.allSatisfy { byte in
            switch byte {
            case 0x30...0x39, 0x41...0x5A, 0x61...0x7A,
                 0x27, 0x28, 0x29, 0x2B, 0x5F, 0x2C, 0x2D, 0x2E, 0x2F,
                 0x3A, 0x3D, 0x3F, 0x20:
                return true
            default:
                return false
            }
        }
    }

    private static func uploadedFile(in body: Data, boundary: String) -> Data? {
        // Swifter 1.5's convenience parser accepts delimiter prefixes without checking
        // their required CRLF or closing-marker suffix, so validate the framing here.
        let bytes = [UInt8](body)
        let delimiter = Array("--\(boundary)".utf8)
        let separator = Array("\r\n--\(boundary)".utf8)
        let headerTerminator: [UInt8] = [0x0D, 0x0A, 0x0D, 0x0A]
        let lineEnding: [UInt8] = [0x0D, 0x0A]
        let closingMarker: [UInt8] = [0x2D, 0x2D]

        guard bytes.starts(with: delimiter),
              bytes.count >= delimiter.count + lineEnding.count,
              bytes[delimiter.count..<(delimiter.count + lineEnding.count)].elementsEqual(lineEnding) else {
            return nil
        }

        var cursor = delimiter.count + lineEnding.count
        var selectedFile: Data?

        while cursor <= bytes.count {
            guard let headerEnd = find(headerTerminator, in: bytes, startingAt: cursor),
                  let headers = parsePartHeaders(Array(bytes[cursor..<headerEnd])) else {
                return nil
            }
            let contentStart = headerEnd + headerTerminator.count

            guard let separatorStart = findValidSeparator(separator, in: bytes, startingAt: contentStart) else {
                return nil
            }
            let contents = Data(bytes[contentStart..<separatorStart])
            let nextPartStart = separatorStart + separator.count

            guard let disposition = headers["content-disposition"],
                  let parsedDisposition = parseParameterizedHeader(disposition),
                  parsedDisposition.value.caseInsensitiveCompare("form-data") == .orderedSame,
                  let names = parsedDisposition.parameters["name"],
                  names.count == 1,
                  let name = names.first else {
                return nil
            }

            if name == "file" {
                let fileNames = parsedDisposition.parameters["filename"]
                guard let fileNames, fileNames.count == 1, let fileName = fileNames.first else {
                    return nil
                }
                // Empty filenames are unselected inputs; nonempty filenames may
                // still identify a valid zero-byte file.
                if !fileName.isEmpty {
                    guard selectedFile == nil else {
                        return nil
                    }
                    selectedFile = contents
                }
            }

            guard nextPartStart + lineEnding.count <= bytes.count else {
                return nil
            }
            let suffix = bytes[nextPartStart..<(nextPartStart + lineEnding.count)]
            if suffix.elementsEqual(lineEnding) {
                cursor = nextPartStart + lineEnding.count
                continue
            }

            guard nextPartStart + closingMarker.count <= bytes.count,
                  bytes[nextPartStart..<(nextPartStart + closingMarker.count)].elementsEqual(closingMarker) else {
                return nil
            }
            let end = nextPartStart + closingMarker.count
            guard end == bytes.count || (end + lineEnding.count <= bytes.count &&
                  bytes[end..<(end + lineEnding.count)].elementsEqual(lineEnding)) else {
                return nil
            }
            return selectedFile
        }

        return nil
    }

    private static func parsePartHeaders(_ bytes: [UInt8]) -> [String: String]? {
        guard let rawHeaders = String(bytes: bytes, encoding: .utf8), !rawHeaders.isEmpty else {
            return nil
        }

        var headers: [String: String] = [:]
        for line in rawHeaders.components(separatedBy: "\r\n") {
            guard let colon = line.firstIndex(of: ":") else {
                return nil
            }
            let name = String(line[..<colon]).lowercased()
            let value = String(line[line.index(after: colon)...]).trimmingCharacters(in: .whitespaces)
            guard !name.isEmpty,
                  name.utf8.allSatisfy(isTokenByte),
                  headers[name] == nil else {
                return nil
            }
            headers[name] = value
        }
        return headers
    }

    private static func parseParameterizedHeader(_ header: String) -> ParameterizedHeader? {
        guard let segments = splitHeaderSegments(header),
              let value = segments.first?.trimmingCharacters(in: .whitespacesAndNewlines),
              !value.isEmpty else {
            return nil
        }

        var parameters: [String: [String]] = [:]
        for segment in segments.dropFirst() {
            let trimmed = segment.trimmingCharacters(in: .whitespacesAndNewlines)
            guard let equals = trimmed.firstIndex(of: "=") else {
                return nil
            }
            let name = String(trimmed[..<equals]).trimmingCharacters(in: .whitespaces).lowercased()
            let rawValue = String(trimmed[trimmed.index(after: equals)...]).trimmingCharacters(in: .whitespaces)
            guard !name.isEmpty,
                  name.utf8.allSatisfy(isTokenByte),
                  let parameterValue = parseParameterValue(rawValue) else {
                return nil
            }
            parameters[name, default: []].append(parameterValue)
        }

        return ParameterizedHeader(value: value, parameters: parameters)
    }

    private static func splitHeaderSegments(_ header: String) -> [String]? {
        var segments: [String] = []
        var current: [UInt8] = []
        var quoted = false
        var escaped = false

        for byte in header.utf8 {
            if quoted {
                current.append(byte)
                if escaped {
                    escaped = false
                } else if byte == 0x5C {
                    escaped = true
                } else if byte == 0x22 {
                    quoted = false
                }
            } else if byte == 0x22 {
                quoted = true
                current.append(byte)
            } else if byte == 0x3B {
                segments.append(String(decoding: current, as: UTF8.self))
                current.removeAll(keepingCapacity: true)
            } else {
                current.append(byte)
            }
        }

        guard !quoted, !escaped else {
            return nil
        }
        segments.append(String(decoding: current, as: UTF8.self))
        return segments
    }

    private static func parseParameterValue(_ rawValue: String) -> String? {
        let bytes = Array(rawValue.utf8)
        guard let first = bytes.first else {
            return nil
        }

        if first != 0x22 {
            guard bytes.allSatisfy(isTokenByte) else {
                return nil
            }
            return rawValue
        }

        guard bytes.count >= 2, bytes.last == 0x22 else {
            return nil
        }

        var decoded: [UInt8] = []
        var index = 1
        while index < bytes.count - 1 {
            let byte = bytes[index]
            if byte == 0x5C {
                index += 1
                guard index < bytes.count - 1 else {
                    return nil
                }
                decoded.append(bytes[index])
            } else if byte == 0x22 || (byte < 0x20 && byte != 0x09) || byte == 0x7F {
                return nil
            } else {
                decoded.append(byte)
            }
            index += 1
        }
        return String(bytes: decoded, encoding: .utf8)
    }

    private static func find(_ needle: [UInt8], in bytes: [UInt8], startingAt start: Int) -> Int? {
        guard !needle.isEmpty,
              start >= 0,
              bytes.count >= needle.count,
              start <= bytes.count - needle.count else {
            return nil
        }

        for index in start...(bytes.count - needle.count) where bytes[index..<(index + needle.count)].elementsEqual(needle) {
            return index
        }
        return nil
    }

    private static func findValidSeparator(_ separator: [UInt8], in bytes: [UInt8], startingAt start: Int) -> Int? {
        var searchStart = start
        while let candidate = find(separator, in: bytes, startingAt: searchStart) {
            let suffixStart = candidate + separator.count
            let hasNextPart = suffixStart + 2 <= bytes.count
                && bytes[suffixStart..<(suffixStart + 2)].elementsEqual([0x0D, 0x0A])
            let isClosing = suffixStart + 2 <= bytes.count
                && bytes[suffixStart..<(suffixStart + 2)].elementsEqual([0x2D, 0x2D])
            if hasNextPart || isClosing {
                return candidate
            }
            searchStart = candidate + 1
        }
        return nil
    }

    private static func hexadecimal(_ bytes: SHA256.Digest) -> String {
        let alphabet = Array("0123456789abcdef".utf8)
        var output: [UInt8] = []
        for byte in bytes {
            output.append(alphabet[Int(byte >> 4)])
            output.append(alphabet[Int(byte & 0x0F)])
        }
        return String(decoding: output, as: UTF8.self)
    }
}
