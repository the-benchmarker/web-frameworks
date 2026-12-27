require "athena"
require "digest/sha256"
require "json"
require "http/formdata"
require "mime/multipart"
require "uri/params"

module Benchmark
  ID               = /\A[0-9]{8}\z/
  SEED             = /\A[a-z]{8}\z/
  BOUNDARY         = /\A[0-9A-Za-z'()+_,.\/:=? -]{0,69}[0-9A-Za-z'()+_,.\/:=?-]\z/
  TOKEN            = /\A[!#$%&'*+\-.^_`|~0-9A-Za-z]+\z/
  JSON_MEDIA_TYPES = ["application/json", "application/jsonrequest", "text/x-json"]

  def self.empty : AHTTP::Response
    response("")
  end

  def self.user(id : String, *, encoded : Bool = true) : AHTTP::Response
    id = URI.decode(id) if encoded
    return error_response(400) unless ID.matches?(id)
    json_response({id: id}.to_json)
  rescue URI::Error
    error_response(400)
  end

  def self.serialization(request : AHTTP::Request) : AHTTP::Response
    entries = [] of Tuple(String, String)
    URI::Params.parse(request.request.query || "") { |key, value| entries << {key, value} }
    return error_response(400) unless entries.size == 1 && entries[0][0] == "seed"
    seed = entries[0][1]
    return error_response(400) unless SEED.matches?(seed)
    json_response(Array.new(100) { {seed: seed} }.to_json)
  rescue URI::Error
    error_response(400)
  end

  def self.deserialization(request : AHTTP::Request) : AHTTP::Response
    raw = request.request
    unless json_media_type?(media_type(raw))
      return error_response(415, raw)
    end
    return error_response(400, raw) unless raw.query.to_s.empty?

    body = raw.body.try(&.gets_to_end) || ""
    items = JSON.parse(body).as_h?.try(&.["items"]?).try(&.as_a?)
    return error_response(400, raw) unless items && items.size == 100

    sum = 0_i64
    items.each do |item|
      id = item.as_h?.try(&.["id"]?).try(&.raw)
      value = case id
              when Int64
                id
              when Float64
                if id.finite? && id >= 0 && id <= 1_000_000 && id == id.floor
                  id.to_i64
                end
              end
      return error_response(400, raw) unless value && value >= 0 && value <= 1_000_000
      sum += value
    end
    json_response({count: 100, checksum: sum}.to_json)
  rescue JSON::ParseException | IO::Error
    error_response(400, request.request)
  end

  def self.upload(request : AHTTP::Request) : AHTTP::Response
    raw = request.request
    return error_response(415, raw) unless media_type(raw) == "multipart/form-data"

    boundary = MIME::Multipart.parse_boundary(raw.headers["Content-Type"]? || "")
    return error_response(400, raw) unless boundary && BOUNDARY.matches?(boundary)

    file_parts = 0
    first = nil.as(UInt8?)
    last = nil.as(UInt8?)
    checksum = nil.as(String?)
    HTTP::FormData.parse(raw) do |part|
      next unless part.name == "file"
      filename = part.filename
      next if filename == ""
      file_parts += 1
      next unless filename

      digest = Digest::SHA256.new
      buffer = Bytes.new(65_536)
      while (count = part.body.read(buffer)) > 0
        chunk = buffer[0, count]
        first ||= chunk[0]
        last = chunk[count - 1]
        digest.update(chunk)
      end
      checksum = digest.final.hexstring
    end

    return error_response(400, raw) unless file_parts == 1 && checksum
    json_response({first_byte: first, last_byte: last, checksum: checksum}.to_json)
  rescue HTTP::FormData::Error | MIME::Multipart::Error | IO::Error | ArgumentError
    error_response(400, request.request)
  end

  private def self.media_type(request : HTTP::Request) : String
    (request.headers["Content-Type"]? || "").split(';', 2)[0].strip.downcase
  end

  private def self.json_media_type?(type : String) : Bool
    return true if JSON_MEDIA_TYPES.includes?(type)
    parts = type.split('/', 2)
    return false unless parts.size == 2
    subtype = parts[1]
    TOKEN.matches?(parts[0]) && TOKEN.matches?(subtype) && subtype.size > 5 && subtype.ends_with?("+json")
  end

  private def self.response(body : String, status : Int32 = 200, json : Bool = false) : AHTTP::Response
    headers = HTTP::Headers{"Date" => HTTP.format_time(Time.utc)}
    headers["Content-Type"] = "application/json" if json
    AHTTP::Response.new(body, status: status, headers: headers)
  end

  private def self.json_response(body : String) : AHTTP::Response
    response(body, json: true)
  end

  private def self.error_response(status : Int32, request : HTTP::Request? = nil) : AHTTP::Response
    request.body.try &.skip_to_end if request
    response("", status)
  rescue IO::Error
    response("", status)
  end
end
