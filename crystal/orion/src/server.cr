require "orion"
require "log"
require "./benchmark"

Log.setup(:none)

router MyApplication do
  get "/", ->(context : Context) do
    context.response.print Benchmark.empty(context)
  end

  get "/user/:id", ->(context : Context) do
    context.response.print Benchmark.user(context, context.request.path_params["id"], encoded: true)
  end

  post "/user", ->(context : Context) do
    context.response.print Benchmark.empty(context)
  end

  get "/serialization", ->(context : Context) do
    context.response.print Benchmark.serialization(context)
  end

  post "/deserialization", ->(context : Context) do
    context.response.print Benchmark.deserialization(context)
  end

  post "/upload", ->(context : Context) do
    context.response.print Benchmark.upload(context)
  end
end

application = MyApplication.new
server = HTTP::Server.new { |context| application.call(context) }
server.bind_tcp host: "0.0.0.0", port: 3000, reuse_port: true

Fiber::ExecutionContext.default.resize(maximum: System.cpu_count)
server.listen
