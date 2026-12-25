require "athena"
require "./benchmark_v2"

Log.setup :none

class BenchmarkController < ATH::Controller
  @[ARTA::Get("/")]
  def root_get : AHTTP::Response
    AHTTP::Response.new("", status: 200)
  end

  @[ARTA::Post("/user")]
  def root_post : AHTTP::Response
    AHTTP::Response.new("", status: 200)
  end

  @[ARTA::Get("/user/{id}")]
  def user(id : String) : AHTTP::Response
    BenchmarkV2.user(id)
  end

  @[ARTA::Get("/serialization")]
  def serialization(request : AHTTP::Request) : AHTTP::Response
    BenchmarkV2.serialization(request.request)
  end

  @[ARTA::Post("/deserialization")]
  def deserialization(request : AHTTP::Request) : AHTTP::Response
    BenchmarkV2.deserialization(request.request)
  end

  @[ARTA::Post("/upload")]
  def upload(request : AHTTP::Request) : AHTTP::Response
    BenchmarkV2.upload(request.request)
  end
end

Fiber::ExecutionContext.default.resize(maximum: System.cpu_count)
ATH.run reuse_port: true
