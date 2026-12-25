defmodule Server.MixProject do
  use Mix.Project

  def project do
    [
      app: :server,
      version: "0.1.0",
      elixir: "~> 1.20",
      start_permanent: Mix.env() == :prod,
      releases: [server: [include_executables_for: [:unix]]],
      deps: [
        {:plug, "~> 1.20.3"},
        {:jason, "~> 1.4"},
        {:bandit, "~> 1.16.0"}
      ]
    ]
  end

  def application, do: [mod: {Server.Application, []}, extra_applications: [:crypto]]
end
