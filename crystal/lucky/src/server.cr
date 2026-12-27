require "lucky"
require "log"
require "./benchmark"

Log.setup(:none)

require "../config/setup"
require "./actions/api_action"

server = HTTP::Server.new([
  Lucky::RouteHandler.new,
])

Fiber::ExecutionContext.default.resize(maximum: System.cpu_count)

server.bind_tcp host: "0.0.0.0", port: 3000, reuse_port: true
server.listen
