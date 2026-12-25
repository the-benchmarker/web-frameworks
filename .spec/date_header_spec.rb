require 'rspec/expectations'
require_relative 'support/http_helpers'

RSpec.describe 'expect_date_header' do
  include HttpHelpers

  let(:now) { Time.utc(2026, 12, 24, 19, 0, 0) }

  def response_with(*dates)
    Net::HTTPOK.new('1.1', '200', 'OK').tap do |response|
      dates.each { |date| response.add_field('Date', date) }
    end
  end

  def failure(*dates)
    expect_date_header(response_with(*dates), now: now)
    nil
  rescue RSpec::Expectations::ExpectationNotMetError => e
    e.message
  end

  it 'accepts the current time as an IMF-fixdate' do
    expect(failure('Thu, 24 Dec 2026 19:00:01 GMT')).to be_nil
  end

  it 'refuses a response without the header' do
    expect(failure).to eq('expected one Date header, got 0')
  end

  it 'refuses a repeated header' do
    expect(failure('Thu, 24 Dec 2026 19:00:00 GMT', 'Thu, 24 Dec 2026 19:00:00 GMT'))
      .to eq('expected one Date header, got 2')
  end

  it 'refuses the obsolete date formats' do
    expect(failure('Thursday, 24-Dec-26 19:00:00 GMT')).to start_with('Date is not an IMF-fixdate')
    expect(failure('Thu Dec 24 19:00:00 2026')).to start_with('Date is not an IMF-fixdate')
  end

  it 'refuses a time that is not the current one' do
    expect(failure('Thu, 24 Dec 2026 18:00:00 GMT')).to start_with('Date is 3600 seconds from the current time')
  end
end
