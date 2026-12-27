require "digest/sha256"
require "json"

module Benchmark
  ID               = /\A[0-9]{8}\z/
  SEED             = /\A[a-z]{8}\z/
  TOKEN            = /\A[!#$%&'*+\-.^_`|~0-9A-Za-z]+\z/
  JSON_MEDIA_TYPES = ["application/json", "application/jsonrequest", "text/x-json"]

  def self.valid_id?(id : String) : Bool
    ID.matches?(id)
  end

  def self.seed(query_params) : String?
    return nil unless query_params.size == 1
    seeds = query_params.fetch_all("seed")
    return nil unless seeds && seeds.size == 1
    seed = seeds[0]
    SEED.matches?(seed) ? seed : nil
  rescue URI::Error
    nil
  end

  def self.media_type(request) : String
    (request.headers["Content-Type"]? || "").split(';', 2)[0].strip.downcase
  end

  def self.json_media_type?(type : String) : Bool
    return true if JSON_MEDIA_TYPES.includes?(type)
    parts = type.split('/', 2)
    return false unless parts.size == 2
    subtype = parts[1]
    TOKEN.matches?(parts[0]) && TOKEN.matches?(subtype) && subtype.size > 5 && subtype.ends_with?("+json")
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

  def self.describe(io : IO)
    digest = Digest::SHA256.new
    buffer = Bytes.new(65_536)
    first = nil.as(UInt8?)
    last = nil.as(UInt8?)
    while (count = io.read(buffer)) > 0
      chunk = buffer[0, count]
      first ||= chunk[0]
      last = chunk[count - 1]
      digest.update(chunk)
    end
    {first_byte: first, last_byte: last, checksum: digest.final.hexstring}
  end
end
