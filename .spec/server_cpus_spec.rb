require 'tmpdir'
require_relative '../.tasks/helpers'

RSpec.describe 'server_cpu_options' do
  it 'adds nothing when the server is not pinned' do
    expect(server_cpu_options(nil)).to eq('')
  end

  it 'pins the container and shows it the same CPUs as online' do
    source = container_shell_path(File.join(Dir.pwd, '.server-cpus-online'))
    expect(server_cpu_options('0-3'))
      .to eq("--cpuset-cpus=0-3 --mount type=bind,source=#{source}," \
             'target=/sys/devices/system/cpu/online,readonly ')
  end

  it 'only pins when the CPU set cannot be read' do
    expect(server_cpu_options('all')).to eq('--cpuset-cpus=all ')
  end

  it 'keeps a CPU set written with spaces in one shell word' do
    expect(server_cpu_options('0-3, 8')).to start_with('--cpuset-cpus=0-3,8 --mount ')
  end
end

RSpec.describe 'container_cpu_pinning_supported?' do
  it 'supports CPU pinning only for Docker on Linux' do
    expect(container_cpu_pinning_supported?('docker', platform: 'x86_64-linux')).to be(true)
    expect(container_cpu_pinning_supported?('docker', platform: 'x86_64-windows')).to be(false)
    expect(container_cpu_pinning_supported?('podman', platform: 'x86_64-linux')).to be(false)
    expect(container_cpu_pinning_supported?('docker', platform: 'x86_64-linux', enabled: false)).to be(false)
  end
end

RSpec.describe 'cpu_set_enabled?' do
  it 'is enabled by default and accepts common false values' do
    expect(cpu_set_enabled?('true')).to be(true)
    expect(cpu_set_enabled?('false')).to be(false)
    expect(cpu_set_enabled?('0')).to be(false)
  end
end

RSpec.describe 'load_generator_prefix' do
  it 'keeps a CPU set written with spaces in one shell word' do
    allow(self).to receive(:system).and_return(true)
    expect(load_generator_prefix('4-7, 12')).to eq('taskset -c 4-7,12 ')
  end
end

RSpec.describe 'write_server_cpus_online' do
  it 'writes the CPU list the way the kernel prints it' do
    Dir.mktmpdir do |dir|
      path = write_server_cpus_online('0-3, 8', dir)
      expect(path).to eq(File.join(dir, '.server-cpus-online'))
      expect(File.read(path)).to eq("0-3,8\n")
    end
  end

  it 'writes nothing without a readable CPU set' do
    Dir.mktmpdir do |dir|
      expect(write_server_cpus_online(nil, dir)).to be_nil
      expect(write_server_cpus_online('all', dir)).to be_nil
      expect(Dir.children(dir)).to be_empty
    end
  end
end
