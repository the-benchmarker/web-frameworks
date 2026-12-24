Bundler.require :default
require_relative 'contract'

module Bench
  class API < Grape::API
    format :json
    def respond_contract(route, id = nil)
      code, headers, body = Contract.call(env, route, id)
      status code
      headers.each { |key, value| header key, value }
      body.join
    end
    get { respond_contract(:empty) }
    get('/user/:id') { respond_contract(:user, params[:id]) }
    post('/user') { respond_contract(:empty) }
    get('/serialization') { respond_contract(:serialize) }
    post('/deserialization') { respond_contract(:deserialize) }
    post('/upload') { respond_contract(:upload) }
  end
end
Bench::API.compile!
run Bench::API
