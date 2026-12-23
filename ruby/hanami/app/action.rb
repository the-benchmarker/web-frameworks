require "hanami/action"
require "json"

module Benchmark
  class Action < Hanami::Action
    private

    def render_json(response, data)
      response.format = :json
      response.body = JSON.generate(data)
    end
  end
end
