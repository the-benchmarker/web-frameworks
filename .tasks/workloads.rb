module BenchmarkWorkloads
  V1_ROUTES = [['GET', '/'], ['GET', '/user/00000042'], ['POST', '/user']].freeze
  DEEP_STATIC = '/api/v2/organizations/current/projects/active/releases/latest/builds/summary'.freeze
  DEEP_CAPTURE = '/api/v2/organizations/00000042/projects/active/releases/00000007/builds/summary'.freeze
  CAPTURE_PATTERN = %r{\A/api/v2/organizations/[0-9]{8}/projects/active/releases/[0-9]{8}/builds/(summary|history)\z}
  MISSES = ['/missing', DEEP_STATIC.sub('/summary', '/history'), DEEP_CAPTURE.sub('/summary', '/history')].freeze
  ROUTING_ROUTES = ['/', '/user/00000042', DEEP_STATIC, DEEP_CAPTURE, *MISSES].map { |path| ['GET', path] }.freeze

  # GET / and POST /user remain required by the v2 correctness contract.
  V2_ROUTES = [
    ['GET', '/user/00000042'], ['GET', DEEP_STATIC], ['GET', DEEP_CAPTURE],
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
    'user_post.lua' => [['POST', '/user']],
    'user_id.lua' => [['GET', %r{\A/user/[^/]+\z}]],
    'deep_capture.lua' => [['GET', CAPTURE_PATTERN]],
    'serialization.lua' => [['GET', '/serialization']],
    'deserialization.lua' => [['POST', '/deserialization']],
    'upload.lua' => [['POST', '/upload']]
  }.freeze

  def self.routes(specs: 'v2', deep_routing: false)
    raise ArgumentError, 'specs must be v1 or v2' unless %w[v1 v2].include?(specs)

    return SHARED_ROUTES unless ENV.key?('ROUTES')

    if ENV.fetch('ROUTES') == 'v2-routing'
      return specs == 'v2' && deep_routing ? ROUTING_ROUTES : SHARED_ROUTES
    end

    ENV.fetch('ROUTES').split(',').map do |route|
      method, path = route.split(':', 2)
      unless method && path&.start_with?('/')
        raise ArgumentError,
              "Invalid route #{route.inspect}; expected METHOD:/path"
      end

      [method.upcase, path]
    end
  end

  def self.results_directory(routes)
    misses = routes.any? do |method, path|
      method == 'GET' && (MISSES.include?(path) || (CAPTURE_PATTERN.match?(path) && path.end_with?('/history')))
    end
    misses ? '.routing-results' : '.results'
  end

  def self.request(method, uri, root: Dir.pwd, specs: 'v2')
    path = uri.split('?', 2).first
    script = ROUTES_BY_SCRIPT.find do |_, routes|
      routes.any? do |route_method, route_path|
        method == route_method && (route_path.is_a?(Regexp) ? route_path.match?(path) : route_path == path)
      end
    end&.first || 'default.lua'

    # The legacy ID workload sends the fixed path as given.
    script = 'default.lua' if specs == 'v1' && script == 'user_id.lua'

    options = ['--method', method, '--script', File.join(root, '.load_scripts', script)]
    arguments = [root]
    arguments << File.basename(path) if script == 'deep_capture.lua'
    { options: options, arguments: arguments }
  end
end
