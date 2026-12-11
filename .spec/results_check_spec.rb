require_relative '../.tasks/helpers'

# A data.json document with symbol keys. Each framework is
# [language, label, version, rate, cpu_us_per_request, allotted_cores].
def results_doc(*frameworks)
  doc = { frameworks: [], metrics: [] }
  frameworks.each_with_index do |(language, label, version, rate, cpu_us, allotted), id|
    doc[:frameworks] << { id: id, language: language, label: label, version: version, specs: 'v2' }
    [64, 256, 512].each do |level|
      cores = rate * cpu_us / 1_000_000.0
      values = { total_requests_per_s: rate, server_cpu_cores: cores, server_cpu_saturation: cores / allotted }
      values.each do |metric, value|
        doc[:metrics] << { framework_id: id, level: level, label: metric.to_s, value: value }
      end
    end
  end
  doc
end

def board(count, cost: 10.0, rate: 200_000, allotted: 4, version: '1.0')
  Array.new(count) { |i| ['go', "fw#{i}", version, rate + i, cost + i, allotted] }
end

RSpec.describe 'results_problems' do
  let(:previous) { results_doc(*board(20)) }

  it 'accepts a re-run of the same code on the same host' do
    current = results_doc(*board(20, cost: 10.5, rate: 195_000))
    expect(results_problems(previous, current)).to be_empty
  end

  it 'reports frameworks missing from the export' do
    current = results_doc(*board(20).first(6))
    expect(results_problems(previous, current)).to include(match(/14 of the 20 frameworks .* are missing/))
  end

  it 'reports pinned and unpinned servers in one export' do
    rows = board(20)
    rows[0][5] = 16
    expect(results_problems(previous, results_doc(*rows))).to include(match(/different CPU allotments/))
  end

  it 'reports a host that needs more CPU per request for unchanged code' do
    current = results_doc(*board(20, cost: 18.0, rate: 180_000))
    expect(results_problems(previous, current)).to include(match(/need \+\d+% server CPU per request/))
  end

  it 'accepts a cheaper host when every framework was re-measured' do
    current = results_doc(*board(20, cost: 6.0, rate: 230_000))
    expect(results_problems(previous, current)).to be_empty
  end

  it 'reports a cheaper host when the other frameworks keep their old results' do
    rows = board(20)
    rows.first(5).each do |row|
      row[3] += 30_000
      row[4] = 6.0
    end
    expect(results_problems(previous, results_doc(*rows)))
      .to include(match(/need -\d+% server CPU per request .* while 15 others keep their previous results/)
        .and(include('(go/fw5, go/fw6, go/fw7, ...)')))
  end

  it 'does not count a framework that answered in neither export as keeping its results' do
    unanswered = ['nim', 'scorper', '1.2', 0, 10.0, 4]
    previous = results_doc(*board(20), unanswered)
    current = results_doc(*board(20, cost: 6.0, rate: 230_000), unanswered)
    expect(results_problems(previous, current)).to be_empty
  end

  it 'ignores frameworks whose version changed' do
    current = results_doc(*board(20, cost: 18.0, rate: 180_000, version: '2.0'))
    expect(results_problems(previous, current)).to be_empty
  end

  it 'gives no host verdict on too few re-measured frameworks' do
    rows = board(20)
    rows.first(3).each do |row|
      row[3] += 1
      row[4] = 30.0
    end
    expect(results_problems(previous, results_doc(*rows))).to be_empty
  end
end
