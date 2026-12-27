Marten.configure do |config|
  config.debug = false
  config.host = "0.0.0.0"
  config.port = 3000
  config.port_reuse = true
  config.allowed_hosts = ["*"]
  config.log_level = Log::Severity::None
end
