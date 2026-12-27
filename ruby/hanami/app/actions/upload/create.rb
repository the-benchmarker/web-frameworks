module Benchmark
  module Actions
    module Upload
      class Create < Benchmark::Action
        def handle(request, response)
          contract(request, response, :upload)
        end
      end
    end
  end
end
