require 'syro'
require_relative 'contract'

App = Syro.new do
  respond_contract = lambda do |route, id = nil|
    code, headers, body = Contract.call(env, route, id)
    res.status = code
    headers.each { |key, value| res.headers[key] = value }
    body.each { |chunk| res.write(chunk) }
  end

  get { respond_contract.call(:empty) }
  on 'user' do
    on :id do
      get { respond_contract.call(:user, inbox[:id]) }
    end
    post { respond_contract.call(:empty) }
  end
  on 'serialization' do
    get { respond_contract.call(:serialize) }
  end
  on 'deserialization' do
    post { respond_contract.call(:deserialize) }
  end
  on 'upload' do
    post { respond_contract.call(:upload) }
  end
end
