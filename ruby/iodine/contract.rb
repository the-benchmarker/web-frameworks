require 'rack'
require 'json'
require 'digest'
require 'uri'

module Contract
  module_function

  def json(value)
    [200, { 'content-type' => 'application/json' }, [JSON.generate(value)]]
  end

  def empty(status = 200)
    [status, {}, []]
  end

  def call(env, route, id = nil)
    request = Rack::Request.new(env)
    case route
    when :empty then empty
    when :user
      id.is_a?(String) && /\A[0-9]{8}\z/.match?(id) ? json(id: id) : empty(400)
    when :serialize
      pairs = URI.decode_www_form(env['QUERY_STRING'].to_s)
      return empty(400) unless pairs.length == 1 && pairs[0][0] == 'seed' && /\A[a-z]{8}\z/.match?(pairs[0][1])
      json(Array.new(100) { { seed: pairs[0][1] } })
    when :deserialize
      type = request.media_type.to_s.downcase
      return empty(415) unless %w[application/json text/x-json application/jsonrequest].include?(type) || /\A[^\/\s]+\/[^\/\s]+\+json\z/.match?(type)
      return empty(400) unless env['QUERY_STRING'].to_s.empty?
      data = JSON.parse(request.body.read)
      items = data.is_a?(Hash) ? data['items'] : nil
      return empty(400) unless items.is_a?(Array) && items.length == 100
      return empty(400) unless items.all? { |i| i.is_a?(Hash) && (n = i['id']).is_a?(Numeric) && n.finite? && n.between?(0, 1_000_000) && n == n.to_i }
      json(count: 100, checksum: items.sum { |i| i['id'].to_i })
    when :upload
      return empty(415) unless request.media_type.to_s.downcase == 'multipart/form-data'
      begin
        boundary = request.content_type.to_s.match(/;\s*boundary=(?:"([^"]*)"|([^;\s]*))/i)&.captures&.compact&.first
        return empty(400) unless boundary && /\A[0-9A-Za-z'()+_,.\/:=? -]{1,70}\z/.match?(boundary) && !boundary.end_with?(' ')
        params = request.POST
        pairs = env['rack.request.form_pairs'] || []
        candidates = pairs.select { |k, v| k == 'file' && !(v.is_a?(Hash) && v[:filename] == '') }
        return empty(400) unless candidates.length == 1
        file = candidates.first[1]
        return empty(400) unless file.is_a?(Hash) && file[:tempfile]
        io = file[:tempfile]
        io.rewind
        digest = Digest::SHA256.new
        first = last = nil
        while (chunk = io.read(65_536)) && !chunk.empty?
          first ||= chunk.getbyte(0)
          last = chunk.getbyte(-1)
          digest.update(chunk)
        end
        json(first_byte: first, last_byte: last, checksum: digest.hexdigest)
      ensure
        (env['rack.tempfiles'] || []).each { |f| f.close! rescue nil }
      end
    else empty(404)
    end
  rescue StandardError
    empty(400)
  end
end
