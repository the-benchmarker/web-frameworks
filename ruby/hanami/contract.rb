require 'digest'
require 'json'
require 'rack'
require 'uri'

module Contract
  JSON_TYPES = %w[application/json text/x-json application/jsonrequest].freeze
  JSON_SUFFIX = %r{\A[^/;\s]+/[^/;\s]+\+json\z}
  BOUNDARY = %r{\A[0-9A-Za-z'()+_,./:=? -]{1,70}(?<! )\z}
  CHUNK_SIZE = 64 * 1024

  module_function

  def call(env, route, id = nil)
    request = Rack::Request.new(env)

    case route
    when :empty then empty
    when :user then user(id)
    when :serialize then serialize(env)
    when :deserialize then deserialize(request, env)
    when :upload then upload(request, env)
    else empty(404)
    end
  rescue StandardError
    empty(400)
  end

  def json(value)
    [200, { 'content-type' => 'application/json' }, [JSON.generate(value)]]
  end

  def empty(status = 200)
    [status, {}, []]
  end

  def user(id)
    return empty(400) unless id.is_a?(String) && /\A[0-9]{8}\z/.match?(id)

    json(id: id)
  end

  def serialize(env)
    query = env['QUERY_STRING'].to_s
    return empty(400) if query.include?('&')

    pairs = URI.decode_www_form(query)
    return empty(400) unless pairs.one? && pairs.first.first == 'seed'

    seed = pairs.first.last
    return empty(400) unless /\A[a-z]{8}\z/.match?(seed)

    json(Array.new(100) { { seed: seed } })
  end

  def deserialize(request, env)
    type = request.media_type.to_s.downcase
    return empty(415) unless JSON_TYPES.include?(type) || JSON_SUFFIX.match?(type)
    return empty(400) unless env['QUERY_STRING'].to_s.empty?

    rewind_body(env)
    data = JSON.parse(request.body.read)
    items = data.is_a?(Hash) ? data['items'] : nil
    return empty(400) unless valid_items?(items)

    json(count: items.length, checksum: items.sum { |item| item['id'].to_i })
  end

  def valid_items?(items)
    items.is_a?(Array) && items.length == 100 && items.all? do |item|
      item.is_a?(Hash) && valid_id?(item['id'])
    end
  end

  def valid_id?(id)
    (id.is_a?(Integer) || id.is_a?(Float)) && id.finite? &&
      id.between?(0, 1_000_000) && id == id.to_i
  end

  def upload(request, env)
    return empty(415) unless request.media_type.to_s.downcase == 'multipart/form-data'

    boundary = Rack::Multipart::Parser.parse_boundary(request.content_type)
    return empty(400) unless BOUNDARY.match?(boundary.to_s)

    tempfiles = track_tempfiles(env)
    begin
      rewind_body(env)
      request.POST
      file = selected_file(env['rack.request.form_pairs'] || [])
      return empty(400) unless file

      upload_response(file[:tempfile])
    ensure
      cleanup_tempfiles(tempfiles + (env['rack.tempfiles'] || []))
    end
  end

  def rewind_body(env)
    input = env['rack.input']
    input.rewind if input.respond_to?(:rewind)
  end

  def track_tempfiles(env)
    tempfiles = []
    factory = env['rack.multipart.tempfile_factory'] || Rack::Multipart::Parser::TEMPFILE_FACTORY
    env['rack.multipart.tempfile_factory'] = lambda do |filename, content_type|
      factory.call(filename, content_type).tap { |tempfile| tempfiles << tempfile }
    end
    tempfiles
  end

  def selected_file(pairs)
    file_pairs = pairs.select { |key, _| key == 'file' }
    selected = file_pairs.reject { |_, value| unselected_file?(value) }
    return unless selected.one?

    file = selected.first.last
    file if file.is_a?(Hash) && file[:tempfile]
  end

  def unselected_file?(value)
    value.is_a?(Hash) && (value[:filename] || value['filename']) == ''
  end

  def upload_response(io)
    io.rewind
    digest = Digest::SHA256.new
    first_byte = last_byte = nil

    while (chunk = io.read(CHUNK_SIZE))
      break if chunk.empty?

      first_byte ||= chunk.getbyte(0)
      last_byte = chunk.getbyte(-1)
      digest.update(chunk)
    end

    json(first_byte: first_byte, last_byte: last_byte, checksum: digest.hexdigest)
  end

  def cleanup_tempfiles(tempfiles)
    tempfiles.uniq.each do |tempfile|
      tempfile.close!
    rescue StandardError
      next
    end
  end

  class UploadValidation
    def initialize(app)
      @app = app
    end

    def call(env)
      return @app.call(env) unless upload_request?(env)
      return @app.call(env) unless Rack::MediaType.type(env['CONTENT_TYPE']) == 'multipart/form-data'

      tempfiles = Contract.track_tempfiles(env)
      boundary = Rack::Multipart::Parser.parse_boundary(env['CONTENT_TYPE'])
      return [400, {}, []] unless Contract::BOUNDARY.match?(boundary.to_s)

      @app.call(env)
    rescue StandardError
      [400, {}, []]
    ensure
      Contract.cleanup_tempfiles(tempfiles + (env['rack.tempfiles'] || [])) if tempfiles
    end

    private

    def upload_request?(env)
      env['REQUEST_METHOD'] == 'POST' && env['PATH_INFO'] == '/upload'
    end
  end

  class RequestValidation
    def initialize(app)
      @app = app
    end

    def call(env)
      tempfiles = nil
      contract_body = %w[/deserialization /upload].include?(env['PATH_INFO'])
      env['IODINE_HAS_BODY'] = false if contract_body

      case [env['REQUEST_METHOD'], env['PATH_INFO']]
      when ['GET', '/serialization']
        response = Contract.call(env, :serialize)
        return response unless response[0] == 200
      when ['POST', '/deserialization']
        return [415, {}, []] unless json_media_type?(env['CONTENT_TYPE'])
        return [400, {}, []] unless env['QUERY_STRING'].to_s.empty?
      when ['POST', '/upload']
        return [415, {}, []] unless Rack::MediaType.type(env['CONTENT_TYPE']) == 'multipart/form-data'

        boundary = Rack::Multipart::Parser.parse_boundary(env['CONTENT_TYPE'])
        return [400, {}, []] unless Contract::BOUNDARY.match?(boundary.to_s)

        tempfiles = Contract.track_tempfiles(env)
        Contract.rewind_body(env)
        Rack::Request.new(env).POST
      end

      env['router.parsed_body'] = true if contract_body
      @app.call(env)
    rescue StandardError
      [400, {}, []]
    ensure
      Contract.cleanup_tempfiles(tempfiles + (env['rack.tempfiles'] || [])) if tempfiles
    end

    private

    def json_media_type?(content_type)
      type = Rack::MediaType.type(content_type).to_s.downcase
      Contract::JSON_TYPES.include?(type) || Contract::JSON_SUFFIX.match?(type)
    end
  end
end
