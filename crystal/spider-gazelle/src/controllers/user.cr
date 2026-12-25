require "./benchmark_v2"

class User < Application
  base "/user"

  get "/", :index do
    head :ok
  end

  get "/:id", :show do
    body = BenchmarkV2.user(context, route_params["id"])
    render json: body, status: response.status_code
  end

  post "/", :create do
    head :ok
  end
end
