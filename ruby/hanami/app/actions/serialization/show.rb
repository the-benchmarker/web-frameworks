module Benchmark
  module Actions
    module Serialization
      class Show < Benchmark::Action
        def handle(request, response)
          seed = request.GET["seed"]
          halt :bad_request unless seed.is_a?(String) && seed.match?(/\A[a-z]{8}\z/)

          render_json(response, Array.new(100) { { seed: seed } })
        end
      end
    end
  end
end
