require "http/server"
require "athena-routing"
require "log"
require "./benchmark_v2"

Log.setup(:none)

handler = ART::RoutingHandler.new

handler.add "root", ART::Route.new("/", methods: "GET") do
end

handler.add "user", ART::Route.new("/user/{id}", methods: "GET") do |ctx, params|
  ctx.response << BenchmarkV2.user(ctx, URI.decode(params["id"].not_nil!))
end

handler.add "new_user", ART::Route.new("/user", methods: "POST") do
end

handler.add "serialization", ART::Route.new("/serialization", methods: "GET") do |ctx, _params|
  ctx.response << BenchmarkV2.serialization(ctx)
end

handler.add "deserialization", ART::Route.new("/deserialization", methods: "POST") do |ctx, _params|
  ctx.response << BenchmarkV2.deserialization(ctx)
end

handler.add "upload", ART::Route.new("/upload", methods: "POST") do |ctx, _params|
  ctx.response << BenchmarkV2.upload(ctx)
end

Fiber::ExecutionContext.default.resize(maximum: System.cpu_count)
server = HTTP::Server.new([handler.compile])
server.bind_tcp host: "0.0.0.0", port: 3000, reuse_port: true
server.listen
