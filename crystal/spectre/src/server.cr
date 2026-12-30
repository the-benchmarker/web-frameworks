require "spectre"
require "log"
require "./benchmark"

Log.setup(:none)

app = Spectre.new

app.get("/") do |req, res|
  res.send Benchmark.empty(HTTP::Server::Context.new(req.raw, res.raw))
end

app.post("/user") do |req, res|
  res.send Benchmark.empty(HTTP::Server::Context.new(req.raw, res.raw))
end

app.get("/user/:id") do |req, res|
  context = HTTP::Server::Context.new(req.raw, res.raw)
  res.send Benchmark.user(context, req.params["id"], encoded: true)
end

app.get("/serialization") do |req, res|
  context = HTTP::Server::Context.new(req.raw, res.raw)
  res.send Benchmark.serialization(context)
end

app.post("/deserialization") do |req, res|
  context = HTTP::Server::Context.new(req.raw, res.raw)
  res.send Benchmark.deserialization(context)
end

app.post("/upload") do |req, res|
  context = HTTP::Server::Context.new(req.raw, res.raw)
  res.send Benchmark.upload(context)
end

Fiber::ExecutionContext.default.resize(maximum: System.cpu_count)
app.build!
server = HTTP::Server.new { |context| app.call(context) }
server.bind_tcp("0.0.0.0", 3000, reuse_port: true)
server.listen
