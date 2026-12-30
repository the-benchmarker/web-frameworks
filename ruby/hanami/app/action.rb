require 'hanami/action'
require_relative '../contract'

module Benchmark
  class Action < Hanami::Action
    private

    def contract(request, response, route, id = nil)
      response_status, headers, response_body = Contract.call(request.env, route, id)
      response.status = response_status
      response.format = :json if headers['content-type'] == 'application/json'
      response.headers.merge!(headers)
      response.body = response_body.join
    end
  end
end
