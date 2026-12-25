Amber::Server.configure do |app|
  pipeline :web do
  end

  routes :web do
    get "/", ApplicationController, :index
    get "/user/:id", ApplicationController, :get
    post "/user", ApplicationController, :create
    get "/serialization", ApplicationController, :serialization
    post "/deserialization", ApplicationController, :deserialization
    post "/upload", ApplicationController, :upload
  end
end
