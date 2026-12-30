class UserCreateHandler < BenchmarkHandler
  protect_from_forgery false

  def post
    with_date(head(200))
  end
end
