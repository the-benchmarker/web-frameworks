require 'camping'
require 'logger'
require_relative 'contract'

Camping::Firewatch.logger = Logger.new(File::NULL)
Camping.goes :App

module App
  module Helpers
    def contract(route, id = nil)
      response_status, headers, response_body = ::Contract.call(env, route, id)
      r(response_status, response_body.join, headers)
    end
  end

  module Controllers
    class Index < R '/'
      def get
        contract(:empty)
      end
    end

    class User < R '/user/([^/]+)'
      def get(raw_id)
        contract(:user, raw_id)
      end
    end

    class Creator < R '/user'
      def post
        contract(:empty)
      end
    end

    class Serialization < R '/serialization'
      def get
        contract(:serialize)
      end
    end

    class Deserialization < R '/deserialization'
      def post
        contract(:deserialize)
      end
    end

    class Upload < R '/upload'
      def post
        contract(:upload)
      end
    end
  end
end
