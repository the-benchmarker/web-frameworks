require "runcobo"
require "log"
require "./benchmark"
require "./base_action"
require "./actions"

ENV["SKIP_LOG"] = "true"
Log.setup(:none)

Fiber::ExecutionContext.default.resize(maximum: System.cpu_count)
Runcobo.start(host: "0.0.0.0", port: 3000, reuse_port: true, cert: nil, key: nil)
