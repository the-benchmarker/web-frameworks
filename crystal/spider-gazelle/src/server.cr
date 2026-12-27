require "option_parser"
require "./benchmark"
require "./config"

port = 3000
host = "0.0.0.0"
thread_count = System.cpu_count.to_i

OptionParser.parse(ARGV.dup) do |parser|
  parser.banner = "Usage: #{PROGRAM_NAME} [arguments]"

  parser.on("-w COUNT", "--workers=COUNT", "Specifies the number of threads to handle requests") do |count|
    thread_count = count.to_i
  end

  parser.on("-r", "--routes", "List the application routes") do
    ActionController::Server.print_routes
    exit 0
  end

  parser.on("-v", "--version", "Display the application version") do
    puts "#{APP_NAME} v#{VERSION}"
    exit 0
  end

  parser.on("-h", "--help", "Show this help") do
    puts parser
    exit 0
  end
end

server = ActionController::Server.new(port, host)
server.threads(thread_count)

Process.on_terminate do
  server.close
end

server.run
