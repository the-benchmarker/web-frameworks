# Iodine loads config/boot.rb before starting the server and its workers.
Iodine::Logger.level = :none if defined?(Iodine::Logger)
