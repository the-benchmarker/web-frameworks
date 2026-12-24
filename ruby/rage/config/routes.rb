Rage.routes.draw do
  get "/", to: "application#index"
  get "/user/:id", to: "application#user"
  post "/user", to: "application#register_user"
  get "/serialization", to: "application#serialize"
  post "/deserialization", to: "application#deserialize"
  post "/upload", to: "application#upload"
end
