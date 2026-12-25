require "./benchmark_v2"

class ContractRoutes < Application
  base "/"

  get "/serialization", :serialization do
    body = BenchmarkV2.serialization(context)
    render json: body, status: response.status_code
  end

  post "/deserialization", :deserialization do
    body = BenchmarkV2.deserialization(context)
    render json: body, status: response.status_code
  end

  post "/upload", :upload do
    body = BenchmarkV2.upload(context)
    render json: body, status: response.status_code
  end
end
