require 'rack/app'
require_relative 'contract'

class App < Rack::App
  def contract_response(route, id = nil)
    code, response_headers, body = Contract.call(env, route, id)
    Rack::Response.new(body, code, response_headers)
  end

  get '' do
    contract_response(:empty)
  end
  get '/user/:id' do
    contract_response(:user, Rack::Utils.unescape_path(params['id']))
  end
  post '/user' do
    contract_response(:empty)
  end
  get '/serialization' do
    contract_response(:serialize)
  end
  post '/deserialization' do
    contract_response(:deserialize)
  end
  post '/upload' do
    contract_response(:upload)
  end
end

run App
