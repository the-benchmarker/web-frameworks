class SerializationHandler < BenchmarkHandler
  def get
    if seed = Benchmark.seed(request.query_params)
      with_date(json(Array.new(100) { {seed: seed} }))
    else
      head(400)
    end
  rescue URI::Error
    head(400)
  end
end
