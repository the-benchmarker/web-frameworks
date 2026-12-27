require "digest/sha256"
require "http/formdata"
require "mime/multipart"

class UploadHandler < Marten::Handler
  protect_from_forgery false

  # RFC 2046 boundary characters (bchars), with the final character excluded
  # from the space character (bcharsnospace).
  BOUNDARY_FORMAT = /\A[0-9A-Za-z'()+_,.\/:=? -]{0,69}[0-9A-Za-z'()+_,.\/:=?-]\z/

  def post
    content_type = request.headers["Content-Type"]? || ""
    return head(415) unless content_type.split(';', 2)[0].strip.downcase == "multipart/form-data"

    boundary = MIME::Multipart.parse_boundary(content_type)
    return head(400) unless boundary && BOUNDARY_FORMAT.matches?(boundary)

    # Parse the multipart body directly: Marten's request data params cannot
    # distinguish unselected file inputs (filename="") from plain text fields,
    # which the benchmark contract treats differently when counting repeats.
    fields = 0
    first = nil.as(UInt8?)
    last = nil.as(UInt8?)
    checksum = nil.as(String?)

    HTTP::FormData.parse(IO::Memory.new(request.body), boundary) do |part|
      next unless part.name == "file"
      filename = part.filename
      next if filename == ""
      fields += 1
      next unless filename

      digest = Digest::SHA256.new
      buffer = Bytes.new(65_536)
      while (count = part.body.read(buffer)) > 0
        chunk = buffer[0, count]
        first ||= chunk[0]
        last = chunk[count - 1]
        digest.update(chunk)
      end
      checksum = digest.final.hexstring
    end

    return head(400) unless fields == 1 && checksum
    json({first_byte: first, last_byte: last, checksum: checksum})
  rescue HTTP::FormData::Error | MIME::Multipart::Error | IO::Error | ArgumentError
    head(400)
  end
end
