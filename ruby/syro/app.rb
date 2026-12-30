require 'syro'
require_relative 'contract'

module SyroContract
  module_function

  def call(req, res, route, id = nil)
    response_status, headers, response_body = Contract.call(req.env, route, id)
    res.status = response_status
    headers.each { |key, value| res[key] = value }
    res.write response_body.join
  end
end

App = Syro.new do
  get do
    SyroContract.call(req, res, :empty)
  end

  on 'user' do
    on :id do
      get do
        raw_id = inbox[:id] || inbox['id']
        id = Rack::Utils.unescape_path(raw_id.to_s)
        SyroContract.call(req, res, :user, id)
      end
    end

    post do
      SyroContract.call(req, res, :empty)
    end
  end

  on 'serialization' do
    get do
      SyroContract.call(req, res, :serialize)
    end
  end

  on 'deserialization' do
    post do
      SyroContract.call(req, res, :deserialize)
    end
  end

  on 'upload' do
    post do
      SyroContract.call(req, res, :upload)
    end
  end
end
