class DeserializationHandler < BenchmarkHandler
  protect_from_forgery false

  def post
    unless Benchmark.json_media_type?(Benchmark.media_type(request))
      return head(415)
    end

    return head(400) unless request.query_params.empty?

    if checksum = Benchmark.checksum(request.body)
      with_date(json({count: 100, checksum: checksum}))
    else
      head(400)
    end
  rescue URI::Error | IO::Error
    head(400)
  end
end
