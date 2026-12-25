require "orion"
require "log"
require "./benchmark_v2"

Log.setup(:none)

router MyApplication do
  get "/", ->(context : Context) do
    context.response.print ""
  end

  get "/user/:id", ->(context : Context) do
    context.response.print BenchmarkV2.user(context, URI.decode(context.request.path_params["id"]))
  end

  post "/user", ->(context : Context) do
    context.response.print ""
  end

  get "/serialization", ->(context : Context) do
    context.response.print BenchmarkV2.serialization(context)
  end

  post "/deserialization", ->(context : Context) do
    context.response.print BenchmarkV2.deserialization(context)
  end

  post "/upload", ->(context : Context) do
    context.response.print BenchmarkV2.upload(context)
  end
end

Fiber::ExecutionContext.default.resize(maximum: System.cpu_count)
MyApplication.start(workers: System.cpu_count, host: "0.0.0.0", port: 3000, reuse_port: true)
