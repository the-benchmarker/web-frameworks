module Benchmark
  class Routes < Hanami::Routes
    root to: 'index.empty'
    get '/user/:id', to: 'user.get'
    post '/user', to: 'index.empty'
    get '/serialization', to: 'serialization.show'
    post '/deserialization', to: 'deserialization.create'
    post '/upload', to: 'upload.create'
  end
end
