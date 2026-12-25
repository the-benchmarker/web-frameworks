defmodule Server.Controller do
  use Phoenix.Controller, namespace: Server

  def index(conn, _params) do
    Plug.Conn.send_resp(conn, 200, "")
  end

  def show(conn, _params) do
    Server.Benchmark.user(conn, conn.path_params["id"])
  end

  def create(conn, _params) do
    Plug.Conn.send_resp(conn, 200, "")
  end

  def serialization(conn, _params), do: Server.Benchmark.serialization(conn)
  def deserialization(conn, _params), do: Server.Benchmark.deserialization(conn)
  def upload(conn, _params), do: Server.Benchmark.upload(conn)
end
