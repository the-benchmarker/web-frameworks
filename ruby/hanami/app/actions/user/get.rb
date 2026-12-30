module Benchmark
  module Actions
    module User
      class Get < Benchmark::Action
        def handle(request, response)
          raw_id = request.env['PATH_INFO'].to_s.match(%r{\A/user/([^/]+)\z})&.captures&.first
          id = Rack::Utils.unescape_path(raw_id) if raw_id
          contract(request, response, :user, id)
        end
      end
    end
  end
end
