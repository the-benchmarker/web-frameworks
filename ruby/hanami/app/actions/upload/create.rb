require 'digest'

module Benchmark
  module Actions
    module Upload
      class Create < Benchmark::Action
        # Let Rack parse the form once and retain the original pairs, including repeated names.
        config.formats.body_parsers.delete('multipart/form-data')

        def handle(request, response)
          files = request.form_pairs.select { |pair| pair.first == 'file' }
          halt :bad_request unless files.one?

          upload = files.first.last
          halt :bad_request unless upload.is_a?(Hash) && upload[:tempfile]

          file = upload[:tempfile]
          first_byte = last_byte = nil
          if file.size.positive?
            file.rewind
            first_byte = file.getbyte
            file.seek(-1, IO::SEEK_END)
            last_byte = file.getbyte
          end

          checksum = Digest::SHA256.file(file.path).hexdigest
          render_json(response, first_byte: first_byte, last_byte: last_byte, checksum: checksum)
        end
      end
    end
  end
end
