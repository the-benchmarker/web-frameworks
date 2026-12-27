Bundler.require :default
require_relative 'contract'

module Bench
  class API < Grape::API
    helpers do
      def contract(route, id = nil)
        response_status, headers, response_body = Contract.call(request.env, route, id)
        status response_status
        headers.each { |key, value| header key, value }
        body response_body.join
      end
    end

    get '/' do
      contract(:empty)
    end

    post '/user' do
      contract(:empty)
    end

    get '/user/:id' do
      raw_id = request.env['PATH_INFO'].to_s.match(%r{\A/user/([^/]+)\z})&.captures&.first
      id = Rack::Utils.unescape_path(raw_id) if raw_id
      contract(:user, id)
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
  end
end

Bench::API.compile!
use Contract::RequestValidation
run Bench::API
