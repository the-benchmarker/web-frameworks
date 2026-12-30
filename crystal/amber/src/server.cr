require "random/secure"
require "./benchmark"
require "../config/application"

# This stateless server needs a signing key only for its own lifetime.
Amber.settings.secret_key_base = Random::Secure.hex(32)
Amber.settings.logging.apply_severity_to_log

Fiber::ExecutionContext.default.resize(maximum: System.cpu_count)
Amber::Server.start
