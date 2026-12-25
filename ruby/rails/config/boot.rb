# The benchmark selects production through config.yaml; let Rails commands choose
# their usual environment when RAILS_ENV is not explicitly set.
ENV['BUNDLE_GEMFILE'] ||= File.expand_path('../Gemfile', __dir__)

require 'bundler/setup'

# Iodine loads config/boot.rb before starting the server and its workers.
Iodine::Logger.level = :none if defined?(Iodine::Logger)
