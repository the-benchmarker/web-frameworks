require_relative '../../contract'

class ApiController < ActionController::API
  def respond_with_contract(route, id = nil)
    code, response_headers, body = Contract.call(request.env, route, id)
    self.status = code
    response_headers.each { |key, value| response.headers[key] = value }
    self.response_body = body
  end
  private :respond_with_contract

  def index = respond_with_contract(:empty)
  def user = respond_with_contract(:user, params[:id])
  def register_user = respond_with_contract(:empty)
  def serialize = respond_with_contract(:serialize)
  def deserialize = respond_with_contract(:deserialize)
  def upload = respond_with_contract(:upload)
end
