require_relative '../../contract'

class ApplicationController < RageController::API
  def index
    contract(:empty)
  end

  def show_user
    raw_id = request.env['PATH_INFO'].to_s.match(%r{\A/user/([^/]+)\z})&.captures&.first
    id = Rack::Utils.unescape_path(raw_id) if raw_id
    contract(:user, id)
  end

  def create_user
    contract(:empty)
  end

  def serialization
    contract(:serialize)
  end

  def deserialization
    contract(:deserialize)
  end

  def upload
    contract(:upload)
  end

  private

  def contract(route, id = nil)
    response_status, response_headers, response_body = Contract.call(request.env, route, id)
    headers.merge!(response_headers)
    body = response_body.join
    body.empty? ? head(response_status) : render(json: body)
  end
end
