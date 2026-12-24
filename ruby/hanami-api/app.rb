require 'hanami/api'
require_relative 'contract'

class App < Hanami::API
  get '/', to: ->(env) { Contract.call(env, :empty) }
  get '/user/:id' do
    status, headers, body = Contract.call(env, :user, params[:id])
    self.status = status
    headers.each { |key, value| self.headers[key] = value }
    body.join
  end
  post '/user', to: ->(env) { Contract.call(env, :empty) }
  get '/serialization', to: ->(env) { Contract.call(env, :serialize) }
  post '/deserialization', to: ->(env) { Contract.call(env, :deserialize) }
  post '/upload', to: ->(env) { Contract.call(env, :upload) }
end
