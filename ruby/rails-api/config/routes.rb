Rails.application.routes.draw do
  get '/' => 'api#index'
  get '/user/:id' => 'api#user'
  post '/user' => 'api#register_user'
  get '/serialization' => 'api#serialize'
  post '/deserialization' => 'api#deserialize'
  post '/upload' => 'api#upload'
end
