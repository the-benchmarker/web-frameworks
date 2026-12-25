require "./benchmark_v2"

class ApplicationController < Amber::Controller::Base
  def index
  end

  def get
    BenchmarkV2.user(context, URI.decode(params[:id]))
  end

  def create
  end

  def serialization
    BenchmarkV2.serialization(context)
  end

  def deserialization
    BenchmarkV2.deserialization(context)
  end

  def upload
    BenchmarkV2.upload(context)
  end
end
