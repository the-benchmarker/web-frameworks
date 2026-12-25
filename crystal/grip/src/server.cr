require "grip"
require "./benchmark_v2"

Log.setup(:none)

class IndexController
  include Grip::Controllers::HTTP

  def get(context : Context) : Context
    context.put_status(200).text("").halt
  end
end

class UserController
  include Grip::Controllers::HTTP

  def get(context : Context) : Context
    id = context.fetch_path_params.["id"]
    context.response.print BenchmarkV2.user(context, id)
    context.halt
  end

  def post(context : Context) : Context
    context.put_status(200).text("").halt
  end
end

class SerializationController
  include Grip::Controllers::HTTP

  def get(context : Context) : Context
    context.response.print BenchmarkV2.serialization(context)
    context.halt
  end
end

class DeserializationController
  include Grip::Controllers::HTTP

  def post(context : Context) : Context
    context.response.print BenchmarkV2.deserialization(context)
    context.halt
  end
end

class UploadController
  include Grip::Controllers::HTTP

  def post(context : Context) : Context
    context.response.print BenchmarkV2.upload(context)
    context.halt
  end
end

class Application
  include Grip::Application

  property handlers : Array(HTTP::Handler) = [
    Grip::Handlers::HTTP.new,
  ] of HTTP::Handler

  def initialize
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
