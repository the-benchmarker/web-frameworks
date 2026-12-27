require "json"

class DeserializationHandler < Marten::Handler
  protect_from_forgery false

  JSON_MEDIA_TYPES = ["application/json", "text/x-json", "application/jsonrequest"]

  def post
    content_type = (request.headers["Content-Type"]? || "").split(';', 2)[0].strip.downcase
    unless JSON_MEDIA_TYPES.includes?(content_type) || (content_type.includes?('/') && content_type.ends_with?("+json"))
      return head(415)
    end

    return head(400) unless request.query_params.empty?

    if checksum = compute_checksum(request.body)
      json({count: 100, checksum: checksum})
    else
      head(400)
    end
  rescue URI::Error
    head(400)
  end

  # Sums 100 integral IDs in 0..1_000_000; returns nil for any invalid body.
  private def compute_checksum(body : String) : Int64?
    items = JSON.parse(body).as_h?.try(&.["items"]?).try(&.as_a?)
    return nil unless items && items.size == 100

    sum = 0_i64
    items.each do |item|
      id = item.as_h?.try(&.["id"]?).try(&.raw)
      value = case id
              when Int64
                id
              when Float64
                id.to_i64 if id.finite? && id >= 0 && id <= 1_000_000 && id == id.floor
              end
      return nil unless value && 0 <= value <= 1_000_000
      sum += value
    end
    sum
  rescue JSON::ParseException
    nil
  end
end
