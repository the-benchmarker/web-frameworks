require 'agoo'
require 'etc'
require_relative 'contract'

Agoo::Log.configure(dir: '', console: false, states: {
  FATAL: false, ERROR: false, WARN: false, INFO: false, DEBUG: false,
  connect: false, request: false, response: false, eval: false, push: false
})
Agoo::Server.init(3000, '.', thread_count: 0, worker_count: [Etc.nprocessors, 1].max, poll_timeout: 0.1)

class Endpoint
  def initialize(route)
    @route = route
  end

  def call(env)
    id = Rack::Utils.unescape_path(env['PATH_INFO'].to_s.delete_prefix('/user/')) if @route == :user
    Contract.call(env, @route, id)
  end
end

Agoo::Server.handle(:GET, '/', Endpoint.new(:empty))
Agoo::Server.handle(:GET, '/user/*', Endpoint.new(:user))
Agoo::Server.handle(:POST, '/user', Endpoint.new(:empty))
Agoo::Server.handle(:GET, '/serialization', Endpoint.new(:serialize))
Agoo::Server.handle(:POST, '/deserialization', Endpoint.new(:deserialize))
Agoo::Server.handle(:POST, '/upload', Endpoint.new(:upload))
Agoo::Server.start
