require 'camping'
require_relative 'contract'

Camping.goes :App

module App
  module Controllers
    module ContractResponse
      def respond_with_contract(route, id = nil)
        code, headers, body = Contract.call(@env, route, id)
        r(code, body.join, headers)
      end
    end

    class Index < R '/'
      include ContractResponse
      def get
        respond_with_contract(:empty)
      end
    end

    class User < R '/user/([^/]+)'
      include ContractResponse
      def get(id)
        respond_with_contract(:user, Rack::Utils.unescape_path(id))
      end
    end

    class Creator < R '/user'
      include ContractResponse
      def post
        respond_with_contract(:empty)
      end
    end

    class Serialization < R '/serialization'
      include ContractResponse
      def get
        respond_with_contract(:serialize)
      end
    end

    class Deserialization < R '/deserialization'
      include ContractResponse
      def post
        respond_with_contract(:deserialize)
      end
    end

    class Upload < R '/upload'
      include ContractResponse
      def post
        respond_with_contract(:upload)
      end
    end
  end
end
