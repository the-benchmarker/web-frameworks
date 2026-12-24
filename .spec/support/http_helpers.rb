require 'digest'
require 'json'
require 'net/http'
require 'stringio'
require 'time'
require 'uri'

module HttpHelpers
  ROOT = File.expand_path('../..', __dir__)
  def http
    if ENV['BENCHMARK_URL']
      uri = URI(ENV.fetch('BENCHMARK_URL'))
      unless uri.scheme == 'http' && uri.host && ['', '/'].include?(uri.path) && !uri.query && !uri.fragment
        raise ArgumentError, 'BENCHMARK_URL must be an HTTP origin'
      end

      host = uri.hostname
      port = uri.port
    else
      directory = File.join(ROOT, ENV.fetch('LANGUAGE'), ENV.fetch('FRAMEWORK'))
      host = File.read(File.join(directory, "ip-#{ENV.fetch('ENGINE')}.txt")).strip
      port = 3000
    end

    Net::HTTP.new(host, port, nil).tap do |client|
      client.open_timeout = 3
      client.read_timeout = 5
      client.write_timeout = 5
      client.max_retries = 0
    end
  end

  def build_request(method, path, body: nil, content_type: nil, headers: {}, chunked: false)
    klass = Net::HTTP.const_get(method.capitalize)
    request = klass.new(path, headers)
    request['Content-Type'] = content_type if content_type

    if chunked
      request['Transfer-Encoding'] = 'chunked'
      request.body_stream = StringIO.new(body.b)
    elsif body
      request.body = body
    end

    request
  end

  def send_request(method, path, **)
    request = build_request(method, path, **)
    http.request(request)
  end

  def expect_status(response, status)
    detail = response.body.to_s.byteslice(0, 500)
    expect(response.code.to_i).to eq(status), "expected HTTP #{status}, got #{response.code}: #{detail}"
  end

  # The one date format a sender may generate (RFC 9110 section 5.6.7).
  IMF_FIXDATE = /\A(?:Mon|Tue|Wed|Thu|Fri|Sat|Sun),\ \d{2}
                 \ (?:Jan|Feb|Mar|Apr|May|Jun|Jul|Aug|Sep|Oct|Nov|Dec)
                 \ \d{4}\ \d{2}:\d{2}:\d{2}\ GMT\z/x

  # How far the Date header may be from this machine's clock, in seconds. It
  # allows for a server that refreshes the value once a second and for the
  # clock of a container VM, not for a value fixed when the server started.
  DATE_TOLERANCE = 60

  # RFC 9110 section 6.6.1: an origin server with a clock sends Date. A server
  # that leaves it out answers with fewer bytes and less work than the others.
  def expect_date_header(response, now: Time.now)
    values = response.get_fields('Date') || []
    expect(values.size).to eq(1), "expected one Date header, got #{values.size}"
    expect(values.first).to match(IMF_FIXDATE), "Date is not an IMF-fixdate: #{values.first.inspect}"
    drift = (Time.httpdate(values.first) - now).abs
    expect(drift).to be <= DATE_TOLERANCE, "Date is #{drift.round} seconds from the current time: #{values.first}"
  end

  def expect_empty_response(response)
    expect_status(response, 200)
    expect(response.body.to_s).to be_empty
  end

  def expect_json_response(response, expected)
    expect_status(response, 200)
    expect(response.content_type).to eq('application/json')
    expect([nil, 'utf-8']).to include(response.type_params['charset']&.downcase)
    expect(JSON.parse(response.body)).to eq(expected)
  end

  def fixture_body
    File.binread(File.join(ROOT, 'deserialization.json'))
  end

  def upload_bytes
    File.binread(File.join(ROOT, 'upload.bin'))
  end

  def json_body(items)
    JSON.generate(items: items)
  end

  def upload_parts(bytes: upload_bytes, filename: 'payload.bin', content_type: 'application/octet-stream')
    [{ name: 'file', body: bytes, filename: filename, content_type: content_type }]
  end

  def multipart_body(parts = upload_parts, boundary: 'benchmark-boundary')
    parts.map do |part|
      disposition = "Content-Disposition: form-data; name=\"#{part.fetch(:name)}\""
      disposition += "; filename=\"#{part.fetch(:filename)}\"" if part.key?(:filename)
      headers = [disposition]
      headers << "Content-Type: #{part[:content_type]}" if part[:content_type]
      "--#{boundary}\r\n#{headers.join("\r\n")}\r\n\r\n".b + part.fetch(:body).b + "\r\n".b
    end.join.b + "--#{boundary}--\r\n".b
  end

  def upload_summary(bytes: upload_bytes)
    {
      'first_byte' => bytes.getbyte(0), 'last_byte' => bytes.getbyte(-1),
      'checksum' => Digest::SHA256.hexdigest(bytes)
    }
  end
end
