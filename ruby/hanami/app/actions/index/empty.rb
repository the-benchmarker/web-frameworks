module Benchmark
  module Actions
    module Index
      class Empty < Benchmark::Action
        def handle(request, response)
          contract(request, response, :empty)
        end
      end
    end
  end
end
