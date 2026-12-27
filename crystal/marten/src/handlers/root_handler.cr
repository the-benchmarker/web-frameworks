class RootHandler < BenchmarkHandler
  def get
    with_date(head(200))
  end
end
