module Benchmark
  module Actions
    module Deserialization
      class Create < Benchmark::Action
        def handle(request, response)
          contract(request, response, :deserialize)
        end
      end
    end
  end
end
