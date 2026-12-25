require 'roda'
require 'json'
require 'digest'
require 'uri'

class App < Roda
  JSON_TYPES = %w[application/json text/x-json application/jsonrequest].freeze

  def self.media_type(request)
    request.media_type&.downcase
  end

  def self.json_type?(type)
    type && (JSON_TYPES.include?(type) || type.match?(%r{\A[^/;\s]+/[^/;\s]+\+json\z}))
  end

  def self.valid_id?(id)
    (id.is_a?(Integer) || id.is_a?(Float)) && id.between?(0, 1_000_000) && id == id.to_i
  end

  def self.json(body)
    [200, { 'content-type' => 'application/json' }, [JSON.generate(body)]]
  end

  route do |r|
    bad_request = ->(status = 400) { r.halt [status, {}, []] }

    r.root do
      ''
    end

    r.on 'user' do
      r.is String do |id|
        r.get do
          id = Rack::Utils.unescape_path(id)
          bad_request.call unless id.match?(/\A[0-9]{8}\z/)
          r.halt App.json({ id: id })
        end
      end

      r.post true do
        ''
      end
    end

    r.get 'serialization' do
      pairs = URI.decode_www_form(r.query_string.to_s)
      bad_request.call unless pairs.length == 1 && pairs[0][0] == 'seed' && pairs[0][1].match?(/\A[a-z]{8}\z/)
      seed = pairs[0][1]
      r.halt App.json(Array.new(100) { { seed: seed } })
    end

    r.post 'deserialization' do
      bad_request.call(415) unless App.json_type?(App.media_type(r))
      bad_request.call unless r.query_string.to_s.empty?
      data = begin
        JSON.parse(r.body&.read.to_s)
      rescue JSON::ParserError
        bad_request.call
      end
      items = data.is_a?(Hash) ? data['items'] : nil
      bad_request.call unless items.is_a?(Array) && items.length == 100
      bad_request.call unless items.all? { |item| item.is_a?(Hash) && App.valid_id?(item['id']) }
      r.halt App.json({ count: items.length, checksum: items.sum { |item| item['id'].to_i } })
    end

    r.post 'upload' do
      bad_request.call(415) unless App.media_type(r) == 'multipart/form-data'
      boundary_match = r.content_type.to_s.match(/;\s*boundary=(?:"([^"]*)"|([^;\s]*))/i)
      boundary = boundary_match && (boundary_match[1] || boundary_match[2])
      bad_request.call unless boundary&.match?(%r{\A[0-9A-Za-z'()+_,\-./:=? ]{1,70}\z})
      tempfiles = []
      factory = r.env['rack.multipart.tempfile_factory'] || Rack::Multipart::Parser::TEMPFILE_FACTORY
      r.env['rack.multipart.tempfile_factory'] = lambda do |filename, content_type|
        tempfile = factory.call(filename, content_type)
        tempfiles << tempfile
        tempfile
      end
      begin
        begin
          params = r.POST
        rescue StandardError
          bad_request.call
        end
        pairs = r.env['rack.request.form_pairs'] || []
        file = params['file']
        bad_request.call unless file.is_a?(Hash) && file[:tempfile] && pairs.one? { |key, _| key == 'file' }
        io = file[:tempfile]
        io.rewind
        bytes = io.read.b
        payload = {
          first_byte: bytes.empty? ? nil : bytes.getbyte(0),
          last_byte: bytes.empty? ? nil : bytes.getbyte(-1),
          checksum: Digest::SHA256.hexdigest(bytes)
        }
        r.halt App.json(payload)
      ensure
        (tempfiles + (r.env['rack.tempfiles'] || [])).uniq.each do |tempfile|
          tempfile.close!
        rescue StandardError
          next
        end
      end
    end
  end
end
