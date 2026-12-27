class Welcome < Application
  base "/"

  get "/", :index do
    Benchmark.empty(context)
    head :ok
  end
end
