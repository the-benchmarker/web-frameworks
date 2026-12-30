require "http/formdata"
require "mime/multipart"

class UploadHandler < BenchmarkHandler
  protect_from_forgery false

  BOUNDARY_FORMAT = /\A[0-9A-Za-z'()+_,.\/:=? -]{0,69}[0-9A-Za-z'()+_,.\/:=?-]\z/

  def post
    content_type = request.headers["Content-Type"]? || ""
    return head(415) unless Benchmark.media_type(request) == "multipart/form-data"

    boundary = MIME::Multipart.parse_boundary(content_type)
    return head(400) unless boundary && BOUNDARY_FORMAT.matches?(boundary)

    file_parts = 0
    first = nil.as(UInt8?)
    last = nil.as(UInt8?)
    checksum = nil.as(String?)

    HTTP::FormData.parse(IO::Memory.new(request.body), boundary) do |part|
      next unless part.name == "file"
      filename = part.filename
      next if filename == ""
      file_parts += 1
      next unless filename

      description = Benchmark.describe(part.body)
      first = description[:first_byte]
      last = description[:last_byte]
      checksum = description[:checksum]
    end

    return head(400) unless file_parts == 1 && checksum
    with_date(json({first_byte: first, last_byte: last, checksum: checksum}))
  rescue HTTP::FormData::Error | MIME::Multipart::Error | IO::Error | ArgumentError
    head(400)
  end
end
