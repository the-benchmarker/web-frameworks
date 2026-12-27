require 'sinatra'
require_relative 'contract'

set :method_override, false
set :logging, false
set :dump_errors, false
set :show_exceptions, false
set :environment, :production

helpers do
  def contract(route, id = nil)
    response_status, headers, response_body = Contract.call(env, route, id)
    response.headers.merge!(headers)
    halt response_status, response_body.join
  end
end

get '/' do
  contract(:empty)
end

get '/user/:id' do
  contract(:user, params[:id])
end

post '/user' do
  contract(:empty)
end

get '/serialization' do
  contract(:serialize)
end

post '/deserialization' do
  contract(:deserialize)
end

post '/upload' do
  contract(:upload)
end
