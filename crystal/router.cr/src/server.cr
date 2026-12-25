# disable logging
require "log"
Log.setup(:none)

require "router"
require "./benchmark_v2"

struct Server
  def draw_routes
    get "/" do |context, params|
      context.response.status_code = 200
      context
    end

    get "/user/:id" do |context, params|
      context.response.print BenchmarkV2.user(context, URI.decode(params["id"]))
      context
    end

    post "/user" do |context, params|
      context.response.status_code = 200
      context
    end

    get "/serialization" do |context, params|
      context.response.print BenchmarkV2.serialization(context)
      context
    end

    post "/deserialization" do |context, params|
      context.response.print BenchmarkV2.deserialization(context)
      context
    end

    post "/upload" do |context, params|
      context.response.print BenchmarkV2.upload(context)
      context
    end
  end

  def initialize
    draw_routes
  end

  def run
    server = HTTP::Server.new(route_handler)
    server.bind_tcp("0.0.0.0", 3000, true)
    server.listen
  end

  include Router
end

Fiber::ExecutionContext.default.resize(maximum: System.cpu_count)
Server.new.run
