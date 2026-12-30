require "athena"
require "log"
require "./benchmark"

Log.setup(:none)

class BenchmarkController < ATH::Controller
  @[ARTA::Get("/")]
  def root_get : AHTTP::Response
    Benchmark.empty
  end

  @[ARTA::Post("/user")]
  def root_post : AHTTP::Response
    Benchmark.empty
  end

  @[ARTA::Get("/user/{id}")]
  def user(id : String) : AHTTP::Response
    Benchmark.user(id)
  end

  @[ARTA::Get("/serialization")]
  def serialization(request : AHTTP::Request) : AHTTP::Response
    Benchmark.serialization(request)
  end

  @[ARTA::Post("/deserialization")]
  def deserialization(request : AHTTP::Request) : AHTTP::Response
    Benchmark.deserialization(request)
  end

  @[ARTA::Post("/upload")]
  def upload(request : AHTTP::Request) : AHTTP::Response
    Benchmark.upload(request)
  end
end

Fiber::ExecutionContext.default.resize(maximum: System.cpu_count)
ATH.run port: 3000, host: "0.0.0.0", reuse_port: true, ssl_context: nil
