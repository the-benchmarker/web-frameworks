require "spectre"
require "log"
require "./benchmark_v2"

Log.setup(:none)
app = Spectre.new

app.get("/") { |_req, res| res.send "" }
app.post("/user") { |_req, res| res.send "" }
app.get("/user/:id") do |req, res|
  context = HTTP::Server::Context.new(req.raw, res.raw)
  res.send BenchmarkV2.user(context, URI.decode(req.params["id"]))
end
app.get("/serialization") do |req, res|
  context = HTTP::Server::Context.new(req.raw, res.raw)
  res.send BenchmarkV2.serialization(context)
end
app.post("/deserialization") do |req, res|
  context = HTTP::Server::Context.new(req.raw, res.raw)
  res.send BenchmarkV2.deserialization(context)
end
app.post("/upload") do |req, res|
  context = HTTP::Server::Context.new(req.raw, res.raw)
  res.send BenchmarkV2.upload(context)
end

Fiber::ExecutionContext.default.resize(maximum: System.cpu_count)
app.build!
server = HTTP::Server.new { |context| app.call(context) }
server.bind_tcp("0.0.0.0", 3000, reuse_port: true)
server.listen
