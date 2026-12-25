module Benchmark
  module Actions
    module Deserialization
      class Create < Benchmark::Action
        config.formats.accept :json

        def handle(request, response)
          items = request.params[:items]
          halt :bad_request unless items.is_a?(Array) && items.length == 100

          checksum = items.sum do |item|
            halt :bad_request unless item.is_a?(Hash) && valid_id?(item[:id])

            item[:id].to_i
          end
          render_json(response, count: items.length, checksum: checksum)
        end

        private

        def valid_id?(id)
          (id.is_a?(Integer) || id.is_a?(Float)) && id.between?(0, 1_000_000) && id == id.to_i
        end
      end
    end
  end
end
