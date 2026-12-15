require_relative '../.tasks/workloads'

RSpec.describe BenchmarkWorkloads do
  around do |example|
    routes = ENV.delete('ROUTES')
    example.run
  ensure
    routes ? ENV['ROUTES'] = routes : ENV.delete('ROUTES')
  end

  it 'measures v1 and v2 implementations on the same routes' do
    expect(described_class.routes(specs: 'v1')).to eq(described_class.routes(specs: 'v2'))
  end

  it 'leaves out GET /user/:id, which v1 and v2 answer differently' do
    expect(described_class.routes(specs: 'v1')).to eq([['GET', '/'], ['POST', '/user']])
  end

  it 'measures the routes given in ROUTES instead' do
    ENV['ROUTES'] = 'get:/,GET:/user/42'
    expect(described_class.routes(specs: 'v1')).to eq([['GET', '/'], ['GET', '/user/42']])
  end

  it 'rejects an unknown contract' do
    expect { described_class.routes(specs: 'v3') }.to raise_error(ArgumentError)
  end
end
