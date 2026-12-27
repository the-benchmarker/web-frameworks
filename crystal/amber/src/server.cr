require "log"
require "./benchmark"
require "../config/application"

Log.setup(:none)

Fiber::ExecutionContext.default.resize(maximum: System.cpu_count)
Amber::Server.start
