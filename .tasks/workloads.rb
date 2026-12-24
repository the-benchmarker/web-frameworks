module BenchmarkWorkloads
  V1_ROUTES = [['GET', '/'], ['GET', '/user/00000042'], ['POST', '/user']].freeze
  # GET / and POST /user remain required by the v2 correctness contract.
  V2_ROUTES = [
    ['GET', '/user/00000042'],
    ['GET', '/serialization'], ['POST', '/deserialization'], ['POST', '/upload']
  ].freeze
  # What every implementation is measured on while the results page shows v1
  # results for v1 and v2 implementations alike. These two v1 routes require the
  # same response under both contracts. GET /user/:id does not: v1 echoes the ID
  # as plain text, v2 validates it and returns JSON, so ranking it together would
  # compare different work. V2_ROUTES take over once every implementation is v2.
  SHARED_ROUTES = [['GET', '/'], ['POST', '/user']].freeze

  # Lua script => routes it generates.
  ROUTES_BY_SCRIPT = {
    'default.lua' => [['GET', '/'], ['GET', '/user/00000042']],
    'user_post.lua' => [['POST', '/user']],
    'user_id.lua' => [['GET', %r{\A/user/[^/]+\z}]],
    'serialization.lua' => [['GET', '/serialization']],
    'deserialization.lua' => [['POST', '/deserialization']],
    'upload.lua' => [['POST', '/upload']]
  }.freeze

  def self.routes(specs: 'v2')
    raise ArgumentError, 'specs must be v1 or v2' unless %w[v1 v2].include?(specs)

    return SHARED_ROUTES unless ENV.key?('ROUTES')

    ENV.fetch('ROUTES').split(',').map do |route|
      method, path = route.split(':', 2)
      unless method && path&.start_with?('/')
        raise ArgumentError,
              "Invalid route #{route.inspect}; expected METHOD:/path"
      end

      [method.upcase, path]
    end
  end

  def self.request(method, uri, root: Dir.pwd)
    path = uri.split('?', 2).first
    script = ROUTES_BY_SCRIPT.find do |_, routes|
      routes.any? { |route_method, route_path| method == route_method && route_path === path }
    end&.first || 'default.lua'

    options = ['--method', method, '--script', File.join(root, '.load_scripts', script)]
    { options: options, arguments: [root] }
  end
end
