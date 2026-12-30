require "./project"
require "log"

Log.setup(:none)

Fiber::ExecutionContext.default.resize(maximum: System.cpu_count)
Marten.start
