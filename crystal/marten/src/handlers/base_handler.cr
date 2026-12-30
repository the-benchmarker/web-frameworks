# Crystal's HTTP::Server sends no Date header, but RFC 9110 section 6.6.1
# requires one from a server with a clock, and the benchmark checks it.
abstract class BenchmarkHandler < Marten::Handler
  protected def with_date(response : Marten::HTTP::Response) : Marten::HTTP::Response
    headers = response.headers
    headers["Date"] = HTTP.format_time(Time.utc)
    response
  end
end
