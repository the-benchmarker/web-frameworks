require "runcobo"
require "digest/sha256"

ENV["SKIP_LOG"] = "true"

class BaseAction
  # The benchmark contract reports every invalid input as 400 instead of 422.
  protected def render_validation_errors(issues : Array(Runcobo::Validation::Issue), *, status_code : Int32) : HTTP::Server::Context
    render_json({errors: issues}, status_code: status_code == 422 ? 400 : status_code)
  end
end

class UserIdContract < RequestValidation::Contract
  schema do
    required :id, String
  end

  rule :id do |id, errors|
    errors.add(:id, :format) unless id.matches?(/\A[0-9]{8}\z/)
  end
end

class SeedContract < RequestValidation::Contract
  schema do
    required :seed, String
  end

  rule :seed do |seed, errors|
    errors.add(:seed, :format) unless seed.matches?(/\A[a-z]{8}\z/)
  end
end

class Home::Index < BaseAction
  get "/"

  call do
    render_plain ""
  end
end

class Users::CreateUser < BaseAction
  post "/user"

  call do
    render_plain ""
  end
end

class Users::ShowUser < BaseAction
  get "/user/:id"

  call do
    input = validate(UserIdContract)
    render_json({id: input.id})
  end
end

class Serialization < BaseAction
  get "/serialization"

  call do
    seed = validate(SeedContract, strict: true).seed
    render_json(Array.new(100) { {seed: seed} })
  end
end

class Deserialization < BaseAction
  post "/deserialization"

  JSON_ALIASES = {"application/json", "text/x-json", "application/jsonrequest"}

  call do
    type = request.headers["Content-Type"]?.try(&.split(';', 2).first.strip.downcase) || ""
    if !(JSON_ALIASES.includes?(type) || (type.starts_with?("application/") && type.ends_with?("+json")))
      render_plain "", status_code: 415
    elsif request.query
      render_plain "", status_code: 400
    elsif result = checksum(request.runcobo_input.body)
      render_json({count: 100, checksum: result})
    else
      render_plain "", status_code: 400
    end
  end

  # Sums 100 integral IDs in 0..1_000_000; returns nil for any invalid body.
  private def checksum(body : String) : Int64?
    items = JSON.parse(body).as_h?.try(&.["items"]?).try(&.as_a?)
    return nil unless items && items.size == 100
    sum = 0_i64
    items.each do |item|
      id = item.as_h?.try(&.["id"]?).try(&.raw)
      value = case id
              when Int64   then id
              when Float64 then id.to_i64 if id == id.floor && id.finite?
              end
      return nil unless value && 0 <= value <= 1_000_000
      sum += value
    end
    sum
  rescue JSON::ParseException
    nil
  end
end

class Upload < BaseAction
  post "/upload"

  call do
    if request.headers["Content-Type"]?.try(&.split(';', 2).first.strip.downcase) != "multipart/form-data"
      render_plain "", status_code: 415
    else
      render_json(describe(upload("file").file))
    end
  end

  private def describe(file : File)
    file.rewind
    digest = Digest::SHA256.new
    buffer = Bytes.new(65_536)
    first = last = nil
    while (count = file.read(buffer)) > 0
      chunk = buffer[0, count]
      first ||= chunk[0]
      last = chunk[count - 1]
      digest.update(chunk)
    end
    {first_byte: first, last_byte: last, checksum: digest.final.hexstring}
  end
end

Fiber::ExecutionContext.default.resize(maximum: System.cpu_count)
Runcobo.start(reuse_port: true)
