class UserDetailHandler < BenchmarkHandler
  def get
    # Marten route parameters are extracted from the raw path.
    id = URI.decode(params["id"].to_s)
    return head(400) unless Benchmark.valid_id?(id)

    with_date(json({id: id}))
  rescue URI::Error
    head(400)
  end
end
