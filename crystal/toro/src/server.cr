require "toro"
require "log"
require "./benchmark"

Log.setup(:none)

class App < Toro::Router
  def routes
    get do
      context.response.print Benchmark.empty(context)
    end

    on "user" do
      post do
        context.response.print Benchmark.empty(context)
      end

      on :id do
        get do
          context.response.print Benchmark.user(context, inbox[:id], encoded: true)
        end
      end
    end

    on "serialization" do
      get do
        context.response.print Benchmark.serialization(context)
      end
    end

    on "deserialization" do
      post do
        context.response.print Benchmark.deserialization(context)
      end
    end

    on "upload" do
      post do
        context.response.print Benchmark.upload(context)
      end
    end
  end
end

Fiber::ExecutionContext.default.resize(maximum: System.cpu_count)

App.run do |server|
  server.listen "0.0.0.0", 3000, true
end
