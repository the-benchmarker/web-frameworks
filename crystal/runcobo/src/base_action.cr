class BaseAction
  before set_date

  protected def set_date
    response.headers["Date"] = HTTP.format_time(Time.utc)
  end

  # The benchmark contract reports every invalid input as 400 instead of 422.
  protected def render_validation_errors(issues : Array(Runcobo::Validation::Issue), *, status_code : Int32) : HTTP::Server::Context
    render_json({errors: issues}, status_code: status_code == 422 ? 400 : status_code)
  end
end
