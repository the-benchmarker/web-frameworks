Rage.routes.draw do
  get "/", to: "application#index"
  get "/user/:id", to: "application#show_user"
  post "/user", to: "application#create_user"
  get "/serialization", to: "application#serialization"
  post "/deserialization", to: "application#deserialization"
  post "/upload", to: "application#upload"
end
