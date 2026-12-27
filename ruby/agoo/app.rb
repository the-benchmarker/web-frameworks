require 'agoo'
require 'etc'
require_relative 'contract'

Agoo::Log.configure(dir: '',
                    console: false,
                    states: {
                      FATAL: false,
                      ERROR: false,
                      WARN: false,
                      INFO: false,
                      DEBUG: false,
                      connect: false,
                      request: false,
                      response: false,
                      eval: false,
                      push: false
                    })

worker_count = ENV.fetch('AGOO_WORKER_COUNT') { Etc.nprocessors }.to_i
worker_count = 1 if worker_count < 1
Agoo::Server.init(3000, '.', thread_count: 0, worker_count:, poll_timeout: 0.1)

class ContractHandler
  def initialize(route)
    @route = route
  end

  def call(env)
    id = if @route == :user
           raw_id = env['PATH_INFO'].to_s.delete_prefix('/user/')
           Rack::Utils.unescape_path(raw_id)
         end
    Contract.call(env, @route, id)
  end
end

Agoo::Server.handle(:GET, '/', ContractHandler.new(:empty))
Agoo::Server.handle(:GET, '/user/*', ContractHandler.new(:user))
Agoo::Server.handle(:POST, '/user', ContractHandler.new(:empty))
Agoo::Server.handle(:GET, '/serialization', ContractHandler.new(:serialize))
Agoo::Server.handle(:POST, '/deserialization', ContractHandler.new(:deserialize))
Agoo::Server.handle(:POST, '/upload', ContractHandler.new(:upload))

Agoo::Server.start
