require "digest/sha256"
require "json"
require "mime/multipart"
require "uri/params"

module Benchmark
  ID               = /\A[0-9]{8}\z/
  SEED             = /\A[a-z]{8}\z/
  BOUNDARY         = /\A[0-9A-Za-z'()+_,.\/:=? -]{0,69}[0-9A-Za-z'()+_,.\/:=?-]\z/
  TOKEN            = /\A[!#$%&'*+\-.^_`|~0-9A-Za-z]+\z/
  JSON_MEDIA_TYPES = ["application/json", "application/jsonrequest", "text/x-json"]

  def self.valid_id?(id : String) : Bool
    ID.matches?(id)
  end

  def self.seed(query : String?) : String?
    entries = [] of Tuple(String, String)
    URI::Params.parse(query || "") { |key, value| entries << {key, value} }
    return nil unless entries.size == 1 && entries[0][0] == "seed"
    seed = entries[0][1]
    SEED.matches?(seed) ? seed : nil
  rescue URI::Error
    nil
  end

  def self.media_type(request : HTTP::Request) : String
    (request.headers["Content-Type"]? || "").split(';', 2)[0].strip.downcase
  end

  def self.json_media_type?(type : String) : Bool
    return true if JSON_MEDIA_TYPES.includes?(type)
    parts = type.split('/', 2)
    return false unless parts.size == 2
    subtype = parts[1]
    TOKEN.matches?(parts[0]) && TOKEN.matches?(subtype) && subtype.size > 5 && subtype.ends_with?("+json")
  end

  def self.valid_boundary?(request : HTTP::Request) : Bool
    boundary = MIME::Multipart.parse_boundary(request.headers["Content-Type"]? || "")
    !!(boundary && BOUNDARY.matches?(boundary))
  rescue ArgumentError
    false
  end

  def self.checksum(body : String) : Int64?
    items = JSON.parse(body).as_h?.try(&.["items"]?).try(&.as_a?)
    return nil unless items && items.size == 100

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
      return nil unless value && value >= 0 && value <= 1_000_000
      sum += value
    end
    sum
  rescue JSON::ParseException | IO::Error
    nil
  end

  def self.describe(file : File)
    file.rewind
    digest = Digest::SHA256.new
    buffer = Bytes.new(65_536)
    first = nil.as(UInt8?)
    last = nil.as(UInt8?)
    while (count = file.read(buffer)) > 0
      chunk = buffer[0, count]
      first ||= chunk[0]
      last = chunk[count - 1]
      digest.update(chunk)
    end
    {first_byte: first, last_byte: last, checksum: digest.final.hexstring}
  end
end
