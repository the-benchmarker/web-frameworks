require "log"
require "router"
require "./benchmark"

Log.setup(:none)

struct Server
  def draw_routes
    get "/" do |context, _params|
      context.response.print Benchmark.empty(context)
      context
    end

    get "/user/:id" do |context, params|
      context.response.print Benchmark.user(context, params["id"], encoded: true)
      context
    end

    post "/user" do |context, _params|
      context.response.print Benchmark.empty(context)
      context
    end

    get "/serialization" do |context, _params|
      context.response.print Benchmark.serialization(context)
      context
    end

    post "/deserialization" do |context, _params|
      context.response.print Benchmark.deserialization(context)
      context
    end

    post "/upload" do |context, _params|
      context.response.print Benchmark.upload(context)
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
