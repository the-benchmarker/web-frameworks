class User < Application
  base "/user"

  get "/:id", :show do
    body = Benchmark.user(context, route_params["id"])
    render json: body, status: response.status_code
  end

  post "/", :create do
    Benchmark.empty(context)
    head :ok
  end
end
