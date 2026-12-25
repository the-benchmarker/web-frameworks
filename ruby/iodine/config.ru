require 'etc'
require_relative 'contract'

Iodine.workers = Etc.nprocessors

class App
  def call(env)
    request = Rack::Request.new(env)
    path = request.path_info
    route = case [request.request_method, path]
            when ['GET', '/'], ['POST', '/user'] then :empty
            when ['GET', '/serialization'] then :serialize
            when ['POST', '/deserialization'] then :deserialize
            when ['POST', '/upload'] then :upload
            else
              :user if request.get? && path.match?(%r{\A/user/[^/]+\z})
            end
    id = Rack::Utils.unescape_path(path.delete_prefix('/user/')) if route == :user
    Contract.call(env, route, id)
  end
end

run App.new
