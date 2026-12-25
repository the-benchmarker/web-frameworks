require 'rspec/expectations'
require_relative 'http_helpers'
require_relative 'payloads'

World(RSpec::Matchers, HttpHelpers, ContractPayloads)

Before do
  @headers = { 'Accept-Encoding' => 'identity' }
  @chunked = false
end

Before('@v2') do
  @headers['Accept-Encoding'] = 'gzip, deflate, br'
end

# Checked on every successful response of both contracts: those are the
# responses the benchmark measures.
AfterStep do
  expect_date_header(@response) if @response&.code.to_i.between?(200, 299)
end

AfterStep('@v2') do
  if @response
    expect(@response['Content-Encoding']).to be_nil
    expect(@response.instance_variable_get(:@decode_content)).to be_falsey
  end
end
