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

  it 'keeps the routing comparison separate from ranked results' do
    ENV['ROUTES'] = 'v2-routing'
    routes = described_class.routes(deep_routing: true)
    expect(described_class.results_directory(routes)).to eq('.routing-results')
  end

  it 'keeps the shared workloads for implementations without deep routes' do
    ENV['ROUTES'] = 'v2-routing'
    expect(described_class.routes).to eq(described_class::SHARED_ROUTES)
  end

  it 'varies both deep captures for hits and late misses' do
    ENV['ROUTES'] = 'v2-routing'
    scripts = described_class.routes(deep_routing: true).map do |method, path|
      File.basename(described_class.request(method, path)[:options].last)
    end
    hits = %w[default.lua user_id.lua default.lua deep_capture.lua]
    expect(scripts).to eq(hits + %w[default.lua default.lua deep_capture.lua])
  end

  it 'changes only the last segment of the double capture for a late miss' do
    hit = described_class::DEEP_CAPTURE
    miss = hit.sub('/summary', '/history')
    arguments = [hit, miss].map { |path| described_class.request('GET', path)[:arguments].last }
    expect(arguments).to eq(%w[summary history])
  end

  it 'keeps the legacy ID fixed' do
    request = described_class.request('GET', '/user/00000042', specs: 'v1')
    expect(File.basename(request[:options].last)).to eq('default.lua')
  end

  it 'rejects an unknown contract' do
    expect { described_class.routes(specs: 'v3') }.to raise_error(ArgumentError)
  end
end
