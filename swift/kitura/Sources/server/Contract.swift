import Foundation
import CoreFoundation
import Crypto

struct Reply {
    let status: Int
    let body: Data
    let json: Bool
    static let empty = Reply(status: 200, body: Data(), json: false)
    static func error(_ status: Int) -> Reply { Reply(status: status, body: Data(), json: false) }
    static func encoded(_ value: Any) -> Reply {
        guard let data = try? JSONSerialization.data(withJSONObject: value) else { return .error(500) }
        return Reply(status: 200, body: data, json: true)
    }
}

// Implements the request validation and response payloads described in SCENARIO.md.
// The Kitura routes translate between these values and framework requests.
enum Contract {
    static func target(_ items: [URLQueryItem]) -> String {
        var components = URLComponents()
        components.path = "/"
        components.queryItems = items
        return components.string ?? "/"
    }
    static func query(_ target: String) -> [URLQueryItem]? {
        guard let components = URLComponents(string: target) else { return nil }
        return components.queryItems ?? []
    }
    static func media(_ type: String?) -> String {
        (type ?? "").components(separatedBy: ";")[0].trimmingCharacters(in: .whitespacesAndNewlines).lowercased()
    }
    static func isJSONMediaType(_ contentType: String?) -> Bool {
        let value = media(contentType)
        let components = value.split(separator: "/", omittingEmptySubsequences: false)
        guard components.count == 2,
              components.allSatisfy({ !$0.isEmpty && $0.utf8.allSatisfy(isHTTPTokenByte) }) else {
            return false
        }
        let type = components[0]
        let subtype = components[1]
        return (type == "application" && (subtype == "json" || subtype == "jsonrequest"))
            || (type == "text" && subtype == "x-json")
            || (subtype.count > 5 && subtype.hasSuffix("+json"))
    }
    // HTTP tokens consist of ASCII letters, digits, and the punctuation below.
    private static func isHTTPTokenByte(_ byte: UInt8) -> Bool {
        switch byte {
        case 0x30...0x39, // 0-9
             0x41...0x5A, // A-Z
             0x61...0x7A, // a-z
             0x21, 0x23...0x27, 0x2A, 0x2B, 0x2D, 0x2E, // ! # $ % & ' * + - .
             0x5E, 0x5F, 0x60, 0x7C, 0x7E: // ^ _ ` | ~
            return true
        default:
            return false
        }
    }
    static func parameter(_ header: String, _ key: String) -> String? {
        let pattern = "(?:^|;)\\s*" + NSRegularExpression.escapedPattern(for: key) + "\\s*=\\s*(?:\"((?:\\\\.|[^\"])*)\"|([^;\\s]+))"
        guard let regex = try? NSRegularExpression(pattern: pattern, options: .caseInsensitive) else { return nil }
        let ns = header as NSString
        guard let match = regex.firstMatch(in: header, range: NSRange(location: 0, length: ns.length)) else { return nil }
        for index in 1...2 where match.range(at: index).location != NSNotFound {
            return ns.substring(with: match.range(at: index)).replacingOccurrences(of: "\\\"", with: "\"").replacingOccurrences(of: "\\\\", with: "\\")
        }
        return nil
    }
    static func upload(_ contentType: String?, _ body: Data) -> Reply {
        guard media(contentType) == "multipart/form-data" else { return .error(415) }
        guard let boundary = parameter(contentType ?? "", "boundary"), !boundary.isEmpty,
              boundary.utf8.count <= 70, boundary.utf8.allSatisfy({ byte in
                  switch byte {
                  case 48...57, 65...90, 97...122, 39, 40, 41, 43, 95, 44, 45, 46, 47, 58, 61, 63, 32:
                      return true
                  default:
                      return false
                  }
              }),
              !boundary.hasSuffix(" ") else { return .error(400) }
        // Delimiters include CRLF between parts; boundary-like bytes inside the
        // file are only delimiters when followed by CRLF or the closing marker.
        let marker = Data(("--" + boundary).utf8)
        let separator = Data(("\r\n--" + boundary).utf8)
        let headerEnd = Data("\r\n\r\n".utf8)
        let crlf = Data("\r\n".utf8)
        var position = 0
        var file: Data?
        while true {
            guard position + marker.count <= body.count,
                  body[position..<(position + marker.count)] == marker else { return .error(400) }
            position += marker.count
            if position + 2 <= body.count && body[position..<(position + 2)] == Data("--".utf8) {
                let end = position + 2
                // A closing delimiter must end at EOF or be followed by CRLF.
                guard end == body.count || (end + 2 <= body.count && body[end..<(end + 2)] == crlf) else { return .error(400) }
                guard let contents = file else { return .error(400) }
                let digest = SHA256.hash(data: contents).map { String(format: "%02x", $0) }.joined()
                let first: Any = contents.first.map { Int($0) as Any } ?? NSNull()
                let last: Any = contents.last.map { Int($0) as Any } ?? NSNull()
                return .encoded(["first_byte": first, "last_byte": last, "checksum": digest])
            }
            guard position + 2 <= body.count, body[position..<(position + 2)] == crlf else { return .error(400) }
            position += 2
            guard let end = body.range(of: headerEnd, in: position..<body.count),
                  let headers = String(data: body[position..<end.lowerBound], encoding: .utf8) else { return .error(400) }
            let lines = headers.components(separatedBy: "\r\n")
            guard let disposition = lines.first(where: { $0.lowercased().hasPrefix("content-disposition:") }),
                  disposition.lowercased().contains("form-data"), let name = parameter(disposition, "name") else { return .error(400) }
            let start = end.upperBound
            var search = start
            var next: Range<Data.Index>?
            while search < body.count, let candidate = body.range(of: separator, in: search..<body.count) {
                let after = candidate.upperBound
                if after + 2 <= body.count && (body[after..<(after + 2)] == crlf || body[after..<(after + 2)] == Data("--".utf8)) {
                    next = candidate
                    break
                }
                search = candidate.lowerBound + 1
            }
            guard let next else { return .error(400) }
            if name == "file" {
                let filename = parameter(disposition, "filename")
                if filename == nil { return .error(400) }
                // An empty filename is an unselected input, not an empty file.
                if filename != "" {
                    guard file == nil else { return .error(400) }
                    file = Data(body[start..<next.lowerBound])
                }
            }
            position = next.lowerBound + 2
        }
    }
    static func run(_ route: String, id: String = "", target: String = "", contentType: String? = nil, body: Data = Data()) -> Reply {
        switch route {
        case "empty": return .empty
        case "user":
            let decoded = id.removingPercentEncoding ?? id
            guard decoded.utf8.count == 8, decoded.utf8.allSatisfy({ $0 >= 48 && $0 <= 57 }) else { return .error(400) }
            return .encoded(["id": decoded])
        case "serialization":
            guard let items = query(target), items.count == 1, items[0].name == "seed",
                  let seed = items[0].value, seed.utf8.count == 8,
                  seed.utf8.allSatisfy({ $0 >= 97 && $0 <= 122 }) else { return .error(400) }
            return .encoded(Array(repeating: ["seed": seed], count: 100))
        case "deserialization":
            guard isJSONMediaType(contentType) else { return .error(415) }
            guard let itemsQuery = query(target), itemsQuery.isEmpty,
                  let object = try? JSONSerialization.jsonObject(with: body) as? [String: Any],
                  let items = object["items"] as? [[String: Any]], items.count == 100 else { return .error(400) }
            var sum = 0
            for item in items {
                // JSONSerialization bridges booleans as NSNumber too, so exclude
                // them explicitly before accepting integral numeric IDs.
                guard let n = item["id"] as? NSNumber, CFGetTypeID(n) != CFBooleanGetTypeID(),
                      n.doubleValue.isFinite, n.doubleValue >= 0, n.doubleValue <= 1_000_000,
                      n.doubleValue.rounded() == n.doubleValue else { return .error(400) }
                sum += n.intValue
            }
            return .encoded(["count": items.count, "checksum": sum])
        case "upload": return upload(contentType, body)
        default: return .error(404)
        }
    }
}
