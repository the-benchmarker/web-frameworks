require "kemal"
require "log"
require "./benchmark"

Log.setup(:none)

Kemal.config do |cfg|
  cfg.env = "production"
  cfg.serve_static = false
  cfg.logging = false
  cfg.port = 3000
end

get "/" do |env|
  Benchmark.empty(env)
end

get "/user/:id" do |env|
  Benchmark.user(env, env.params.url["id"])
end

post "/user" do |env|
  Benchmark.empty(env)
end

get "/serialization" do |env|
  Benchmark.serialization(env)
end

post "/deserialization" do |env|
  Benchmark.deserialization(env)
end

post "/upload" do |env|
  Benchmark.upload(env)
end

Fiber::ExecutionContext.default.resize(maximum: System.cpu_count)
Kemal.run
