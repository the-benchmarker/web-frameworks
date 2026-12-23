require "rack/media_type"
require "rack/multipart"

class RequestValidation
  # RFC 2046 section 5.1.1 limits even quoted boundaries to 1–70 bchars, with no trailing space.
  BOUNDARY = %r{\A[0-9A-Za-z'()+_,./:=? -]{1,70}(?<! )\z}

  def initialize(app)
    @app = app
  end

  def call(env)
    # Check media types before Hanami parses form or JSON parameters.
    case env["PATH_INFO"]
    when "/serialization"
      # Reject extra pairs before the router merges duplicate keys or parses conflicting types.
      return [400, {}, []] if env["QUERY_STRING"].to_s.include?("&")
    when "/deserialization"
      return [415, {}, []] unless json_media_type?(Rack::MediaType.type(env["CONTENT_TYPE"]))
      return [400, {}, []] unless env["QUERY_STRING"].to_s.empty?

      env["CONTENT_TYPE"] = "application/json"
    when "/upload"
      return [415, {}, []] unless Rack::MediaType.type(env["CONTENT_TYPE"]) == "multipart/form-data"
      return [400, {}, []] unless BOUNDARY.match?(Rack::Multipart::Parser.parse_boundary(env["CONTENT_TYPE"]))
      return with_upload_cleanup(env)
    end

    @app.call(env)
  rescue Rack::BadRequest
    [400, {}, []]
  end

  private

  def json_media_type?(media_type)
    %w[application/json text/x-json application/jsonrequest].include?(media_type) ||
      media_type&.match?(%r{\A[a-z0-9][a-z0-9!#$&^_.+-]*/[a-z0-9][a-z0-9!#$&^_.+-]*\+json\z})
  end

  def with_upload_cleanup(env)
    # Rack only publishes rack.tempfiles after a successful parse. Track partial uploads too.
    files = []
    factory = env["rack.multipart.tempfile_factory"] || Rack::Multipart::Parser::TEMPFILE_FACTORY
    env["rack.multipart.tempfile_factory"] = lambda do |filename, type|
      factory.call(filename, type).tap { |file| files << file }
    end

    # Parse before Hanami constructs its request so Rack errors remain HTTP 400.
    # Both Hanami and the action reuse the cached form pairs.
    Rack::Request.new(env).POST
    @app.call(env)
  ensure
    files.each(&:close!)
  end
end
