require 'cuba'
require_relative 'contract'

module CubaContract
  module_function

  def call(req, res, route, id = nil)
    response_status, headers, response_body = Contract.call(req.env, route, id)
    res.status = response_status
    headers.each { |key, value| res[key] = value }
    res.write response_body.join
  end
end

Cuba.define do
  on get do
    on root do
      CubaContract.call(req, res, :empty)
    end

    on 'user/:id' do |raw_id|
      id = Rack::Utils.unescape_path(raw_id)
      CubaContract.call(req, res, :user, id)
    end

    on 'serialization' do
      CubaContract.call(req, res, :serialize)
    end
  end

  on post do
    on 'user' do
      CubaContract.call(req, res, :empty)
    end

    on 'deserialization' do
      CubaContract.call(req, res, :deserialize)
    end

    on 'upload' do
      CubaContract.call(req, res, :upload)
    end
  end
end
