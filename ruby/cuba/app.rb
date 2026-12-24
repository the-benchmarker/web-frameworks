require 'cuba'
require_relative 'contract'

Cuba.define do
  respond_contract = lambda do |route, id = nil|
    code, headers, body = Contract.call(req.env, route, id)
    res.status = code
    headers.each { |key, value| res.headers[key] = value }
    body.each { |chunk| res.write(chunk) }
  end

  on get do
    on root do
      respond_contract.call(:empty)
    end
    on 'user/:id' do |id|
      respond_contract.call(:user, id)
    end
    on 'serialization' do
      respond_contract.call(:serialize)
    end
  end
  on post do
    on 'user' do
      respond_contract.call(:empty)
    end
    on 'deserialization' do
      respond_contract.call(:deserialize)
    end
    on 'upload' do
      respond_contract.call(:upload)
    end
  end
end
