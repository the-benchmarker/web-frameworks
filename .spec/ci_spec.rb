require 'rake'

load File.expand_path('../.tasks/ci.rake', __dir__)

RSpec.describe 'CI framework selection' do
  def selected_for(path)
    allow(self).to receive(:changed_files).and_return([path])
    selected_frameworks('dart')
  end

  it 'includes each entry that builds the changed source' do
    expect(selected_for('dart/shelf/server.dart')).to eq(%w[shelf shelf-vm])
  end

  it 'keeps changes to an engine config local to that entry' do
    expect(selected_for('dart/shelf-vm/config.yaml')).to eq(%w[shelf-vm])
  end

  it 'keeps an entry without dependents local to itself' do
    expect(selected_for('dart/dox/server.dart')).to eq(%w[dox])
  end

  it 'rebuilds every entry for a shared .libs change' do
    expect(selected_for('dart/.libs/benchmark.dart')).to eq(all_frameworks('dart'))
  end

  it 'rebuilds every entry for a language-wide file' do
    expect(selected_for('dart/Dockerfile')).to eq(all_frameworks('dart'))
    expect(selected_for('dart/config.yaml')).to eq(all_frameworks('dart'))
  end
end
