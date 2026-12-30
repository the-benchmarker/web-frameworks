require "http/server"
require "athena-routing"
require "log"
require "./benchmark"

Log.setup(:none)

handler = ART::RoutingHandler.new

handler.add "root", ART::Route.new("/", methods: "GET") do |ctx, _params|
  ctx.response << Benchmark.empty(ctx)
end

handler.add "user", ART::Route.new("/user/{id}", methods: "GET") do |ctx, params|
  ctx.response << Benchmark.user(ctx, params["id"].not_nil!, encoded: true)
end

handler.add "new_user", ART::Route.new("/user", methods: "POST") do |ctx, _params|
  ctx.response << Benchmark.empty(ctx)
end

handler.add "serialization", ART::Route.new("/serialization", methods: "GET") do |ctx, _params|
  ctx.response << Benchmark.serialization(ctx)
end

handler.add "deserialization", ART::Route.new("/deserialization", methods: "POST") do |ctx, _params|
  ctx.response << Benchmark.deserialization(ctx)
end

handler.add "upload", ART::Route.new("/upload", methods: "POST") do |ctx, _params|
  ctx.response << Benchmark.upload(ctx)
end

Fiber::ExecutionContext.default.resize(maximum: System.cpu_count)
server = HTTP::Server.new([handler.compile])
server.bind_tcp host: "0.0.0.0", port: 3000, reuse_port: true
server.listen
