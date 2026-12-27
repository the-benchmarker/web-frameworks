class ContractRoutes < Application
  base "/"

  get "/serialization", :serialization do
    body = Benchmark.serialization(context)
    render json: body, status: response.status_code
  end

  post "/deserialization", :deserialization do
    body = Benchmark.deserialization(context)
    render json: body, status: response.status_code
  end

  post "/upload", :upload do
    body = Benchmark.upload(context)
    render json: body, status: response.status_code
  end
end
