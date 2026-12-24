module Benchmark
  module Actions
    module User
      class Get < Benchmark::Action
        def handle(request, response)
          id = ::Rack::Utils.unescape_path(request.params[:id])
          halt :bad_request unless id.match?(/\A[0-9]{8}\z/)

          render_json(response, id: id)
        end
      end
    end
  end
end
