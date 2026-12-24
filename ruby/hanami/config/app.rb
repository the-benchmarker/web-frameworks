require 'hanami'

module Benchmark
  class App < Hanami::App
    config.actions.method_override = false
    config.logger.level = :unknown
    config.logger.stream = File::NULL
  end
end
