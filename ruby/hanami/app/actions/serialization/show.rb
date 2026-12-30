module Benchmark
  module Actions
    module Serialization
      class Show < Benchmark::Action
        def handle(request, response)
          contract(request, response, :serialize)
        end
      end
    end
  end
end
