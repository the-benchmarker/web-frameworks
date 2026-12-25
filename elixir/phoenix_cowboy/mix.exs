defmodule Server.MixProject do
  use Mix.Project

  def project do
    [
      app: :server,
      version: "0.1.0",
      elixir: "~> 1.20",
      start_permanent: Mix.env() == :prod,
      deps: deps(),
      releases: [server: [include_executables_for: [:unix]]]
    ]
  end

  def application, do: [mod: {Server.Application, []}, extra_applications: [:crypto]]

  defp deps do
    [
      {:phoenix, "~> 1.8.1"},
      {:jason, "~> 1.4"},
      {:plug_cowboy, "~> 2.9.0"}
    ]
  end
end
