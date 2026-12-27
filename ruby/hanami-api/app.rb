require 'hanami/api'
require_relative 'contract'

class App < Hanami::API
  get '/', to: ->(env) { Contract.call(env, :empty) }
  post '/user', to: ->(env) { Contract.call(env, :empty) }

  get '/user/:id', to: lambda { |env|
    raw_id = env['PATH_INFO'].to_s.match(%r{\A/user/([^/]+)\z})&.captures&.first
    id = Rack::Utils.unescape_path(raw_id) if raw_id
    Contract.call(env, :user, id)
  }

  get '/serialization', to: ->(env) { Contract.call(env, :serialize) }
  post '/deserialization', to: ->(env) { Contract.call(env, :deserialize) }
  post '/upload', to: ->(env) { Contract.call(env, :upload) }
end
