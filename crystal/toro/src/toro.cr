require "toro"
require "log"
require "./benchmark_v2"

Log.setup(:none)

class App < Toro::Router
  def routes
    get do
      context.response.print ""
    end

    on "user" do
      post do
        context.response.print ""
      end

      on :id do
        get do
          context.response.print BenchmarkV2.user(context, URI.decode(inbox[:id]))
        end
      end
    end

    on "serialization" do
      get do
        context.response.print BenchmarkV2.serialization(context)
      end
    end

    on "deserialization" do
      post do
        context.response.print BenchmarkV2.deserialization(context)
      end
    end

    on "upload" do
      post do
        context.response.print BenchmarkV2.upload(context)
      end
    end
  end
end

Fiber::ExecutionContext.default.resize(maximum: System.cpu_count)

App.run do |server|
  server.listen "0.0.0.0", 3000, true
end
