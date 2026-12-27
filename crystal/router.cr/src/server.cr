# disable logging
require "log"
Log.setup(:none)

require "router"
require "digest/sha256"
require "json"
require "mime/multipart"
require "uri/params"

module BenchmarkV2
  ID       = /\A[0-9]{8}\z/
  SEED     = /\A[a-z]{8}\z/
  BOUNDARY = /\A[0-9A-Za-z'()+_,.\/:=? -]{0,69}[0-9A-Za-z'()+_,.\/:=?-]\z/

  def self.user(context : HTTP::Server::Context, id : String) : String
    return bad_request(context) unless ID.matches?(id)
    json(context, {id: id}.to_json)
  end

  def self.serialization(context : HTTP::Server::Context) : String
    entries = [] of Tuple(String, String)
    URI::Params.parse(context.request.query || "") { |key, value| entries << {key, value} }
    return bad_request(context) unless entries.size == 1 && entries[0][0] == "seed"
    seed = entries[0][1]
    return bad_request(context) unless SEED.matches?(seed)
    json(context, Array.new(100) { {seed: seed} }.to_json)
  rescue URI::Error
    bad_request(context)
  end

  def self.deserialization(context : HTTP::Server::Context) : String
    type = media_type(context)
    unless {"application/json", "application/jsonrequest", "text/x-json"}.includes?(type) ||
           (type.includes?('/') && type.ends_with?("+json"))
      return error_response(context, 415)
    end
    return bad_request(context) unless context.request.query.to_s.empty?

    body = context.request.body.try(&.gets_to_end) || ""
    items = JSON.parse(body).as_h?.try(&.["items"]?).try(&.as_a?)
    return bad_request(context) unless items && items.size == 100

    sum = 0_i64
    items.each do |item|
      id = item.as_h?.try(&.["id"]?).try(&.raw)
      value = case id
              when Int64
                id
              when Float64
                id.to_i64 if id.finite? && id >= 0 && id <= 1_000_000 && id == id.floor
              end
      return bad_request(context) unless value && 0 <= value <= 1_000_000
      sum += value
    end
    json(context, {count: 100, checksum: sum}.to_json)
  rescue JSON::ParseException
    bad_request(context)
  end

  def self.upload(context : HTTP::Server::Context) : String
    if media_type(context) != "multipart/form-data"
      return error_response(context, 415)
    end

    type = context.request.headers["Content-Type"]? || ""
    boundary = MIME::Multipart.parse_boundary(type)
    return bad_request(context) unless boundary && BOUNDARY.matches?(boundary)

    fields = 0
    first = nil.as(UInt8?)
    last = nil.as(UInt8?)
    checksum = nil.as(String?)
    HTTP::FormData.parse(context.request) do |part|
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

    return bad_request(context) unless fields == 1 && checksum
    json(context, {first_byte: first, last_byte: last, checksum: checksum}.to_json)
  rescue _ex : HTTP::FormData::Error | MIME::Multipart::Error | IO::Error | ArgumentError
    bad_request(context)
  end

  private def self.media_type(context : HTTP::Server::Context) : String
    (context.request.headers["Content-Type"]? || "").split(';', 2)[0].strip.downcase
  end

  private def self.json(context : HTTP::Server::Context, body : String) : String
    context.response.content_type = "application/json"
    body
  end

  private def self.bad_request(context : HTTP::Server::Context) : String
    error_response(context, 400)
  end

  private def self.error_response(context : HTTP::Server::Context, status : Int32) : String
    context.request.body.try &.skip_to_end
    context.response.status_code = status
    ""
  rescue IO::Error
    context.response.status_code = status
    ""
  end
end

struct Server
  def draw_routes
    get "/" do |context, params|
      context.response.status_code = 200
      context
    end

    get "/user/:id" do |context, params|
      context.response.print BenchmarkV2.user(context, URI.decode(params["id"]))
      context
    end

    post "/user" do |context, params|
      context.response.status_code = 200
      context
    end

    get "/serialization" do |context, params|
      context.response.print BenchmarkV2.serialization(context)
      context
    end

    post "/deserialization" do |context, params|
      context.response.print BenchmarkV2.deserialization(context)
      context
    end

    post "/upload" do |context, params|
      context.response.print BenchmarkV2.upload(context)
      context
    end
  end

  def initialize
    draw_routes
  end

  def run
    server = HTTP::Server.new(route_handler)
    server.bind_tcp("0.0.0.0", 3000, true)
    server.listen
  end

  include Router
end

Fiber::ExecutionContext.default.resize(maximum: System.cpu_count)
Server.new.run
