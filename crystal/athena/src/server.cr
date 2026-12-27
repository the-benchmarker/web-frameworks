require "athena"
require "digest/sha256"
require "json"
require "mime/multipart"
require "uri/params"

Log.setup :none

module BenchmarkV2
  ID       = /\A[0-9]{8}\z/
  SEED     = /\A[a-z]{8}\z/
  BOUNDARY = /\A[0-9A-Za-z'()+_,.\/:=? -]{0,69}[0-9A-Za-z'()+_,.\/:=?-]\z/

  def self.user(id : String) : AHTTP::Response
    return error_response(400) unless ID.matches?(id)
    json({id: id}.to_json)
  end

  def self.serialization(request : HTTP::Request) : AHTTP::Response
    entries = [] of Tuple(String, String)
    URI::Params.parse(request.query || "") { |key, value| entries << {key, value} }
    return error_response(400) unless entries.size == 1 && entries[0][0] == "seed"
    seed = entries[0][1]
    return error_response(400) unless SEED.matches?(seed)
    json(Array.new(100) { {seed: seed} }.to_json)
  rescue URI::Error
    error_response(400)
  end

  def self.deserialization(request : HTTP::Request) : AHTTP::Response
    type = media_type(request)
    unless {"application/json", "application/jsonrequest", "text/x-json"}.includes?(type) ||
           (type.includes?('/') && type.ends_with?("+json"))
      return error_response(415, request)
    end
    return error_response(400, request) unless request.query.to_s.empty?

    body = request.body.try(&.gets_to_end) || ""
    items = JSON.parse(body).as_h?.try(&.["items"]?).try(&.as_a?)
    return error_response(400, request) unless items && items.size == 100

    sum = 0_i64
    items.each do |item|
      id = item.as_h?.try(&.["id"]?).try(&.raw)
      value = case id
              when Int64
                id
              when Float64
                id.to_i64 if id.finite? && id >= 0 && id <= 1_000_000 && id == id.floor
              end
      return error_response(400, request) unless value && 0 <= value <= 1_000_000
      sum += value
    end
    json({count: 100, checksum: sum}.to_json)
  rescue JSON::ParseException
    error_response(400, request)
  end

  def self.upload(request : HTTP::Request) : AHTTP::Response
    return error_response(415, request) unless media_type(request) == "multipart/form-data"
    type = request.headers["Content-Type"]? || ""
    boundary = MIME::Multipart.parse_boundary(type)
    return error_response(400, request) unless boundary && BOUNDARY.matches?(boundary)

    fields = 0
    first = nil.as(UInt8?)
    last = nil.as(UInt8?)
    checksum = nil.as(String?)
    HTTP::FormData.parse(request) do |part|
      next unless part.name == "file"
      filename = part.filename
      next if filename == ""
      fields += 1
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

    return error_response(400, request) unless fields == 1 && checksum
    json({first_byte: first, last_byte: last, checksum: checksum}.to_json)
  rescue _ex : HTTP::FormData::Error | MIME::Multipart::Error | IO::Error | ArgumentError
    error_response(400, request)
  end

  private def self.media_type(request : HTTP::Request) : String
    (request.headers["Content-Type"]? || "").split(';', 2)[0].strip.downcase
  end

  private def self.json(body : String) : AHTTP::Response
    AHTTP::Response.new(body, status: 200, headers: HTTP::Headers{"Content-Type" => "application/json"})
  end

  private def self.error_response(status : Int32, request : HTTP::Request? = nil) : AHTTP::Response
    request.body.try &.skip_to_end if request
    AHTTP::Response.new("", status: status)
  rescue IO::Error
    AHTTP::Response.new("", status: status)
  end
end

class BenchmarkController < ATH::Controller
  @[ARTA::Get("/")]
  def root_get : AHTTP::Response
    AHTTP::Response.new("", status: 200)
  end

  @[ARTA::Post("/user")]
  def root_post : AHTTP::Response
    AHTTP::Response.new("", status: 200)
  end

  @[ARTA::Get("/user/{id}")]
  def user(id : String) : AHTTP::Response
    BenchmarkV2.user(id)
  end

  @[ARTA::Get("/serialization")]
  def serialization(request : AHTTP::Request) : AHTTP::Response
    BenchmarkV2.serialization(request.request)
  end

  @[ARTA::Post("/deserialization")]
  def deserialization(request : AHTTP::Request) : AHTTP::Response
    BenchmarkV2.deserialization(request.request)
  end

  @[ARTA::Post("/upload")]
  def upload(request : AHTTP::Request) : AHTTP::Response
    BenchmarkV2.upload(request.request)
  end
end

Fiber::ExecutionContext.default.resize(maximum: System.cpu_count)
ATH.run reuse_port: true
