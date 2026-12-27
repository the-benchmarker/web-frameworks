require 'roda'
require_relative 'contract'

class App < Roda
  route do |r|
    r.root do
      r.halt Contract.call(r.env, :empty)
    end

    r.on 'user' do
      r.is String do |id|
        r.get do
          id = Rack::Utils.unescape_path(id)
          r.halt Contract.call(r.env, :user, id)
        end
      end

      r.post true do
        r.halt Contract.call(r.env, :empty)
      end
    end

    r.get 'serialization' do
      r.halt Contract.call(r.env, :serialize)
    end

    r.post 'deserialization' do
      r.halt Contract.call(r.env, :deserialize)
    end

    r.post 'upload' do
      r.halt Contract.call(r.env, :upload)
    end
  end
end
