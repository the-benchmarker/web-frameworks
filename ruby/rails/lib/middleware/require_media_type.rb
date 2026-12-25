class RequireMediaType
  # RFC 2046 section 5.1.1 limits even quoted boundaries to 1–70 bchars, with no trailing space.
  BOUNDARY = %r{\A[0-9A-Za-z'()+_,./:=? -]{1,70}(?<! )\z}

  def initialize(app, media_type)
    @app = app
    @media_type = media_type
  end

  def call(env)
    # Controller middleware runs before instrumentation parses parameters. A
    # before_action is too late to guarantee 415 for malformed unsupported bodies.
    if @media_type == 'application/json'
      media_type = Rack::MediaType.type(env['CONTENT_TYPE'])
      return [415, {}, []] unless json_media_type?(media_type)

      # Rails only associates its JSON parameter parser with registered MIME types.
      # Structured syntax suffixes are valid JSON media types but are not registered
      # individually, so parse them through the standard JSON handler. Do this before
      # constructing an ActionDispatch request, which caches the content type.
      env['CONTENT_TYPE'] = 'application/json' if json_suffix?(media_type)
    else
      return [415, {}, []] unless Rack::MediaType.type(env['CONTENT_TYPE']) == @media_type
      return [400, {}, []] unless valid_boundary?(env['CONTENT_TYPE'])
    end

    @app.call(env)
  end

  private

  def valid_boundary?(content_type)
    BOUNDARY.match?(Rack::Multipart::Parser.parse_boundary(content_type))
  rescue Rack::BadRequest
    false
  end

  def json_media_type?(media_type)
    %w[application/json text/x-json application/jsonrequest].include?(media_type) || json_suffix?(media_type)
  end

  def json_suffix?(media_type)
    media_type&.match?(%r{\A[a-z0-9][a-z0-9!#$&^_.+-]*/[a-z0-9][a-z0-9!#$&^_.+-]*\+json\z})
  end
end
