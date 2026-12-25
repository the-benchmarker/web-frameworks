defmodule Server.Application do
  use Application

  def start(_type, _args) do
    children = [
      {Bandit,
       plug: Server,
       port: 3000,
       startup_log: false,
       http_options: [compress: false, log_protocol_errors: false, log_exceptions_with_status_codes: []],
       websocket_options: [enabled: false]}
    ]

    Supervisor.start_link(children, strategy: :one_for_one, name: Server.Supervisor)
  end
end
