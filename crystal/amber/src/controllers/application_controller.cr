class ApplicationController < Amber::Controller::Base
  def index
    Benchmark.empty(context)
  end

  def get
    Benchmark.user(context, params[:id], encoded: true)
  end

  def create
    Benchmark.empty(context)
  end

  def serialization
    Benchmark.serialization(context)
  end

  def deserialization
    Benchmark.deserialization(context)
  end

  def upload
    Benchmark.upload(context)
  end
end
