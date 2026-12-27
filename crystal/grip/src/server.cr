require "grip"
require "log"
require "./benchmark"

Log.setup(:none)

class IndexController
  include Grip::Controllers::HTTP

  def get(context : Context) : Context
    context.put_status(200).text(Benchmark.empty(context)).halt
  end
end

class UserController
  include Grip::Controllers::HTTP

  def get(context : Context) : Context
    context.response.print Benchmark.user(context, context.fetch_path_params["id"])
    context.halt
  end

  def post(context : Context) : Context
    context.put_status(200).text(Benchmark.empty(context)).halt
  end
end

class SerializationController
  include Grip::Controllers::HTTP

  def get(context : Context) : Context
    context.response.print Benchmark.serialization(context)
    context.halt
  end
end

class DeserializationController
  include Grip::Controllers::HTTP

  def post(context : Context) : Context
    context.response.print Benchmark.deserialization(context)
    context.halt
  end
end

class UploadController
  include Grip::Controllers::HTTP

  def post(context : Context) : Context
    context.response.print Benchmark.upload(context)
    context.halt
  end
end

class Application
  include Grip::Application

  property handlers : Array(HTTP::Handler) = [
    Grip::Handlers::HTTP.new,
  ] of HTTP::Handler

  def initialize
    self.host = "0.0.0.0"
    self.port = 3000
    self.reuse_port = true
    self.environment = "PRODUCTION"

    get "/", IndexController
    get "/user/:id", UserController
    post "/user", UserController
    get "/serialization", SerializationController
    post "/deserialization", DeserializationController
    post "/upload", UploadController
  end
end

Fiber::ExecutionContext.default.resize(maximum: System.cpu_count)
Application.new.run
