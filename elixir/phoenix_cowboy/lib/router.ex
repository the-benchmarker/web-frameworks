defmodule Server.Router do
  use Phoenix.Router

  get "/", Server.Controller, :index
  resources "/user", Server.Controller, only: [:show, :create]
  get "/serialization", Server.Controller, :serialization
  post "/deserialization", Server.Controller, :deserialization
  post "/upload", Server.Controller, :upload
end
