require 'sinatra'
require_relative 'contract'
set :logging, false
set :show_exceptions, false
set :protection, false

get '/' do
  halt(*Contract.call(env, :empty))
end
get '/user/:id' do
  halt(*Contract.call(env, :user, params['id']))
end
post '/user' do
  halt(*Contract.call(env, :empty))
end
get '/serialization' do
  halt(*Contract.call(env, :serialize))
end
post '/deserialization' do
  halt(*Contract.call(env, :deserialize))
end
post '/upload' do
  halt(*Contract.call(env, :upload))
end
