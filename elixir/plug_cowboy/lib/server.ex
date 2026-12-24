defmodule Server do
  use Plug.Router

  plug :match
  plug :dispatch

  get "/", do: send_resp(conn, 200, "")
  get "/user/:id", do: Server.Benchmark.user(conn, id)
  post "/user", do: send_resp(conn, 200, "")
  get "/serialization", do: Server.Benchmark.serialization(conn)
  post "/deserialization", do: Server.Benchmark.deserialization(conn)
  post "/upload", do: Server.Benchmark.upload(conn)
  match _, do: send_resp(conn, 404, "")
end
