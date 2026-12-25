import Config

config :server, Server.Endpoint,
  adapter: Bandit.PhoenixAdapter,
  url: [host: "localhost"],
  http: [
    port: 3000,
    startup_log: false,
    http_options: [compress: false, log_protocol_errors: false, log_exceptions_with_status_codes: []]
  ],
  server: true

config :logger,
  default_handler: false,
  compile_time_purge_matching: [
    [level_lower_than: :emergency]
  ]

config :phoenix, :json_library, Jason
