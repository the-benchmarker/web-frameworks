import gleam/bit_array
import gleam/bytes_tree
import gleam/crypto
import gleam/dynamic/decode
import gleam/erlang/process
import gleam/http
import gleam/http/request.{type Request}
import gleam/http/response.{type Response}
import gleam/json
import gleam/list
import gleam/result
import gleam/string
import mist.{type Connection, type ResponseData}

pub fn main() {
  let assert Ok(_) =
    fn(req: Request(Connection)) -> Response(ResponseData) {
      handle_request(req)
    }
    |> mist.new
    |> mist.bind("0.0.0.0")
    |> mist.port(3000)
    |> mist.start

  process.sleep_forever()
}

fn handle_request(req: Request(Connection)) -> Response(ResponseData) {
  case request.path_segments(req), request.method {
    [], http.Get -> empty_response(200)
    ["user", id], http.Get -> handle_user_id(id)
    ["user"], http.Post -> empty_response(200)
    ["serialization"], http.Get -> handle_serialization(req)
    ["deserialization"], http.Post -> handle_deserialization(req)
    ["upload"], http.Post -> handle_upload(req)
    _, _ -> empty_response(404)
  }
}

fn empty_response(status: Int) -> Response(ResponseData) {
  response.new(status)
  |> response.set_body(mist.Bytes(bytes_tree.new()))
}

fn json_response(status: Int, body: String) -> Response(ResponseData) {
  response.new(status)
  |> response.set_body(mist.Bytes(bytes_tree.from_string(body)))
  |> response.set_header("content-type", "application/json")
}

fn handle_user_id(id: String) -> Response(ResponseData) {
  case string.length(id) == 8 && string.every(id, fn(c) { c >= "0" && c <= "9" }) {
    True -> {
      let body = json.object([#("id", json.string(id))]) |> json.to_string
      json_response(200, body)
    }
    False -> empty_response(400)
  }
}

fn handle_serialization(req: Request(Connection)) -> Response(ResponseData) {
  case request.get_query(req) {
    Ok([#("seed", seed)]) -> {
      case string.length(seed) == 8 && string.every(seed, fn(c) { c >= "a" && c <= "z" }) {
        True -> {
          let item = json.object([#("seed", json.string(seed))])
          let items = list.repeat(item, 100)
          let body = json.array(from: items, of: fn(x) { x }) |> json.to_string
          json_response(200, body)
        }
        False -> empty_response(400)
      }
    }
    _ -> empty_response(400)
  }
}

fn get_media_type(req: Request(Connection)) -> String {
  case request.get_header(req, "content-type") {
    Ok(ct) -> {
      case string.split(ct, ";") {
        [first, ..] -> string.trim(first) |> string.lowercase
        [] -> ""
      }
    }
    Error(_) -> ""
  }
}

fn is_json_media_type(media: String) -> Bool {
  media == "application/json"
  || media == "text/x-json"
  || media == "application/jsonrequest"
  || string.ends_with(media, "+json")
}

fn handle_deserialization(req: Request(Connection)) -> Response(ResponseData) {
  let media = get_media_type(req)
  case is_json_media_type(media) {
    False -> empty_response(415)
    True -> {
      case request.get_query(req) {
        Ok([]) -> {
          case mist.read_body(req, 16 * 1024 * 1024) {
            Ok(req_with_body) -> {
              let body = case req_with_body.body {
                mist.Body(bits) -> bits
                _ -> <<>>
              }
              case json.parse_bits(body, deserialization_decoder()) {
                Ok(#(count, checksum)) -> {
                  let response_body =
                    json.object([
                      #("count", json.int(count)),
                      #("checksum", json.int(checksum)),
                    ])
                    |> json.to_string
                  json_response(200, response_body)
                }
                Error(_) -> empty_response(400)
              }
            }
            Error(_) -> empty_response(400)
          }
        }
        _ -> empty_response(400)
      }
    }
  }
}

fn deserialization_decoder() -> decode.Decoder(#(Int, Int)) {
  use items <- decode.field("items", decode.list(item_decoder()))
  case list.length(items) == 100 {
    True -> {
      let checksum = list.fold(items, 0, fn(acc, id) { acc + id })
      decode.success(#(100, checksum))
    }
    False -> decode.fail()
  }
}

fn item_decoder() -> decode.Decoder(Int) {
  use id <- decode.field("id", decode.int)
  case id >= 0 && id <= 1_000_000 {
    True -> decode.success(id)
    False -> decode.fail()
  }
}

fn handle_upload(req: Request(Connection)) -> Response(ResponseData) {
  let media = get_media_type(req)
  case media == "multipart/form-data" {
    False -> empty_response(415)
    True -> {
      case request.get_header(req, "content-type") {
        Ok(ct) -> {
          case extract_boundary(ct) {
            Ok(boundary) -> {
              case mist.read_body(req, 32 * 1024 * 1024) {
                Ok(req_with_body) -> {
                  let body = case req_with_body.body {
                    mist.Body(bits) -> bits
                    _ -> <<>>
                  }
                  parse_multipart(body, boundary)
                }
                Error(_) -> empty_response(400)
              }
            }
            Error(_) -> empty_response(400)
          }
        }
        Error(_) -> empty_response(400)
      }
    }
  }
}

fn extract_boundary(ct: String) -> Result(String, Nil) {
  case string.split(ct, "boundary=") {
    [_, second] -> {
      let boundary = case string.starts_with(second, "\"") {
        True -> {
          case string.split(second, "\"") {
            [_, b, ..] -> b
            _ -> ""
          }
        }
        False -> {
          case string.split(second, ";") {
            [b, ..] -> string.trim(b)
            [] -> ""
          }
        }
      }
      case
        string.length(boundary) > 0
        && string.length(boundary) <= 70
        && !string.ends_with(boundary, " ")
      {
        True -> Ok(boundary)
        False -> Error(Nil)
      }
    }
    _ -> Error(Nil)
  }
}

fn parse_multipart(body: BitArray, boundary: String) -> Response(ResponseData) {
  let body_str = case bit_array.to_string(body) {
    Ok(s) -> s
    Error(_) -> ""
  }
  let delimiter = "--" <> boundary
  let parts = string.split(body_str, delimiter)

  let file_parts =
    list.filter_map(parts, fn(part) {
      case string.contains(part, "name=\"file\"") && string.contains(part, "filename=\"") {
        True -> {
          case string.split(part, "\r\n\r\n") {
            [_, data_with_trailing] -> {
              let data = string.replace(data_with_trailing, "\r\n", "")
              let cleaned = case string.ends_with(data, "--") {
                True -> string.drop_end(data, 2)
                False -> data
              }
              Ok(cleaned)
            }
            _ -> Error(Nil)
          }
        }
        False -> Error(Nil)
      }
    })

  case file_parts {
    [data] -> {
      let bytes = bit_array.from_string(data)
      let size = bit_array.byte_size(bytes)
      let first_byte = case size > 0 {
        True -> {
          case bytes {
            <<first, _::bits>> -> json.int(first)
            _ -> json.null()
          }
        }
        False -> json.null()
      }
      let last_byte = case size > 0 {
        True -> {
          case bytes {
            <<_::bits-size - 8, last>> -> json.int(last)
            _ -> json.null()
          }
        }
        False -> json.null()
      }
      let hash =
        crypto.hash(crypto.Sha256, bytes)
        |> bit_array.base16_encode
        |> string.lowercase

      let response_body =
        json.object([
          #("first_byte", first_byte),
          #("last_byte", last_byte),
          #("checksum", json.string(hash)),
        ])
        |> json.to_string
      json_response(200, response_body)
    }
    _ -> empty_response(400)
  }
}
