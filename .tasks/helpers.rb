require 'etc'
require 'shellwords'

# Prefix that pins the load generator to a CPU set so it cannot contend with the
# server under test. Empty string when LOAD_CPUS is unset, which leaves the
# command byte-identical to the unpinned form.
#
# The probe runs through a real shell: `command` is a builtin, so system() with
# a single string would exec a binary named "command" and always report false.
def load_generator_prefix(load_cpus)
  return '' unless load_cpus

  unless system('sh', '-c', 'command -v taskset', out: File::NULL, err: File::NULL)
    warn "LOAD_CPUS=#{load_cpus} was set but taskset is not available; load generator will NOT be pinned."
    return ''
  end

  "taskset -c #{load_cpus.gsub(/\s+/, '')} "
end

# Number of CPUs named by a cpuset spec such as "0-3,8" (the syntax of both
# --cpuset-cpus and taskset -c). nil when the spec is unset or unreadable, so
# the caller can fall back rather than pin a wrong thread count.
def cpuset_size(spec)
  return nil if spec.nil? || spec.strip.empty?

  spec.split(',').sum do |part|
    first, last = part.strip.split('-', 2)
    return nil unless first&.match?(/\A\d+\z/) && (last.nil? || last.match?(/\A\d+\z/))

    last ? last.to_i - first.to_i + 1 : 1
  end
end

# What the server container reads as /sys/devices/system/cpu/online when
# SERVER_CPUS is set. `rake config` writes it at the repository root.
SERVER_CPUS_ONLINE = '.server-cpus-online'.freeze

# Rootless Podman does not reliably expose the cpuset cgroup controller, and
# Windows hosts do not provide the Linux cgroup interface used by this option.
# Keep CPU pinning for the supported Linux/Docker benchmark path only.
def cpu_set_enabled?(value = ENV.fetch('CPUSET', 'true'))
  !%w[0 false no off].include?(value.to_s.strip.downcase)
end

def container_cpu_pinning_supported?(provider, platform: RUBY_PLATFORM, enabled: cpu_set_enabled?)
  enabled && provider == 'docker' && platform.include?('linux')
end

# Paths in generated container commands must refer to the host running the
# container CLI. In particular, Windows make commonly uses cmd.exe, which does
# not expand the POSIX `$(pwd)` syntax used by the old generated commands.
def container_host_path(path)
  File.expand_path(path).tr('\\', '/')
end

def container_shell_path(path)
  path = container_host_path(path)
  return %("#{path.gsub('"', '\\"')}") if Gem.win_platform?

  Shellwords.escape(path)
end

def container_bind_mount(source, target)
  "--mount type=bind,source=#{container_shell_path(source)},target=#{target},readonly"
end

# docker run options that give the server container its CPUs. Empty string
# when SERVER_CPUS is unset, which leaves the command byte-identical to the
# unpinned form.
#
# --cpuset-cpus limits where the container runs, but the container still
# reports every CPU of the host as online. A server that sizes itself from the
# affinity mask (nproc, Go, Rust, the JVM, .NET, Node's availableParallelism)
# then starts one worker per allotted CPU, while one that asks for the online
# count (sysconf(_SC_NPROCESSORS_ONLN): get_nprocs, std::thread::
# hardware_concurrency, Nim, Dart, Python's os.cpu_count) starts one per host
# CPU. Mounting the allotted set over the online list makes both answers the
# same, so every server is measured with the CPU count it was given.
def server_cpu_options(server_cpus, directory = Dir.pwd)
  return '' unless server_cpus

  options = "--cpuset-cpus=#{server_cpus.gsub(/\s+/, '')} "
  return options unless cpuset_size(server_cpus)

  "#{options}#{container_bind_mount(File.join(directory, SERVER_CPUS_ONLINE), '/sys/devices/system/cpu/online')} "
end

# Writes the file server_cpu_options mounts, in the kernel's own format (a CPU
# list and a newline). Returns its path, nil when there is nothing to write.
def write_server_cpus_online(server_cpus, directory = Dir.pwd)
  return nil unless cpuset_size(server_cpus)

  path = File.join(directory, SERVER_CPUS_ONLINE)
  File.write(path, "#{server_cpus.gsub(/\s+/, '')}\n")
  path
end

# The -R of the fixed-rate latency pass (LATENCY_RATE). "N%" is N percent of
# the closed-loop achieved_rate handed in, nil when that run left no result
# (the caller decides what to do); a plain integer is an absolute rate, the
# same for every framework. Anything else is nil.
def latency_rate_for(spec, achieved)
  spec = spec.to_s.strip
  if (m = spec.match(/\A(\d+(?:\.\d+)?)%\z/))
    return nil unless achieved.is_a?(Numeric) && achieved.positive?

    return [(achieved * m[1].to_f / 100.0).floor, 1].max
  end
  return spec.to_i if spec.match?(/\A\d+\z/) && spec.to_i.positive?

  nil
end

# Total RAM in kB from the text of /proc/meminfo, nil when it has no MemTotal.
def memory_kb_from(meminfo)
  meminfo.to_s[/^MemTotal:\s+(\d+)\s*kB/, 1]&.to_i
end

# CPU model from the text of /proc/cpuinfo. x86 kernels print "model name";
# nil where the kernel does not (arm64), so the caller can fall back.
def cpu_name_from(cpuinfo)
  cpuinfo.to_s[/^model name\s*:\s*(.+)$/, 1]&.strip
end

# What the machine exporting the results actually is, for data.json's hardware
# block. Linux reads /proc; macOS asks sysctl. The architecture stands in for a
# CPU name the kernel does not report.
def host_hardware
  read = ->(path) { File.exist?(path) ? File.read(path) : '' }
  sysctl = ->(key) { `sysctl -n #{key} 2>/dev/null`.strip }
  linux = File.exist?('/proc/meminfo')

  memory = linux ? memory_kb_from(read.call('/proc/meminfo')) : sysctl.call('hw.memsize').to_i / 1024
  cpu_name = linux ? cpu_name_from(read.call('/proc/cpuinfo')) : sysctl.call('machdep.cpu.brand_string')
  cpu_name = Etc.uname[:machine] if cpu_name.nil? || cpu_name.empty?

  { cpus: Etc.nprocessors, memory: memory, cpu_name: cpu_name, os: Etc.uname }
end

# How far the median server CPU per request of unchanged code may move between
# two exports before the host is considered different.
RESULTS_DRIFT_LIMIT = 0.15

# Per framework ("language/label") in a data.json document with symbol keys:
# version, specs and, per concurrency level, the rate, the server CPU time per
# request in microseconds and the cores the server was allotted.
def results_by_framework(data)
  levels = Hash.new { |h, id| h[id] = Hash.new { |l, level| l[level] = {} } }
  data[:metrics].each { |m| levels[m[:framework_id]][m[:level]][m[:label].to_sym] = m[:value].to_f }

  data[:frameworks].to_h do |f|
    measured = levels[f[:id]].filter_map do |level, m|
      rate = m[:total_requests_per_s]
      next unless rate&.positive?

      cores = m[:server_cpu_cores]
      saturation = m[:server_cpu_saturation]
      [level, { rate: rate,
                cpu_us: cores&.positive? ? cores / rate * 1_000_000 : nil,
                allotted: cores&.positive? && saturation&.positive? ? (cores / saturation).round : nil }]
    end
    ["#{f[:language]}/#{f[:label]}", { version: f[:version].to_s, specs: f[:specs], levels: measured.to_h }]
  end
end

# Why an export should not replace the previous results, as sentences; empty
# when it can. Both arguments are data.json documents with symbol keys.
#
# - Frameworks disappeared: exporting a partial run's database replaces the
#   whole board with that run.
# - Servers had different CPU allotments: pinned (SERVER_CPUS) and unpinned
#   measurements cannot be ranked together.
# - Unchanged code changed cost. A framework re-measured with the same version
#   and specs should need the same server CPU per request as before, so when
#   the median over all of them moves, the host changed. A dearer host is
#   always reported; a cheaper one only when some frameworks kept their
#   previous results, because the board would then mix the two hosts. A
#   framework with no measurements in either export (its server never
#   answered) has no results to keep, so it does not count.
def results_problems(previous, current)
  before = results_by_framework(previous)
  after = results_by_framework(current)
  problems = []

  missing = before.keys - after.keys
  if missing.size > before.size / 10
    problems << "#{missing.size} of the #{before.size} frameworks in the previous results are missing " \
                "(#{missing.first(3).join(', ')}, ...)."
  end

  allotments = after.values.flat_map { |f| f[:levels].values.filter_map { it[:allotted] } }.tally
  if allotments.size > 1
    problems << 'Servers ran with different CPU allotments: ' \
                "#{allotments.sort.map { |cores, n| "#{n} measurements on #{cores} cores" }.join(', ')}."
  end

  ratios = after.flat_map do |key, now|
    was = before[key]
    next [] unless was && was[:levels] != now[:levels]
    next [] unless was.values_at(:version, :specs) == now.values_at(:version, :specs)

    now[:levels].filter_map do |level, m|
      old = was[:levels][level]
      m[:cpu_us] / old[:cpu_us] if m[:cpu_us] && old && old[:cpu_us]
    end
  end
  return problems if ratios.size < 10

  sorted = ratios.sort
  drift = ((sorted[(sorted.size - 1) / 2] + sorted[sorted.size / 2]) / 2) - 1
  carried = after.select { |key, f| f[:levels].any? && before[key] && before[key][:levels] == f[:levels] }.keys
  if drift > RESULTS_DRIFT_LIMIT || (drift < -RESULTS_DRIFT_LIMIT && carried.any?)
    problems << format('Frameworks re-measured with unchanged code need %<pct>+.0f%% server CPU per request ' \
                       '(median of %<n>d measurements)%<mix>s.',
                       pct: drift * 100, n: ratios.size,
                       mix: if carried.any?
                              ", while #{carried.size} others keep their previous results " \
                                "(#{carried.first(3).join(', ')}#{', ...' if carried.size > 3})"
                            else
                              ''
                            end)
  end
  problems
end

def normalize_shell(shell)
  shell
    .gsub(/\\\s*\n/, ' ') # escape newlines
    .gsub(/\s+/, ' ') # collapse spaces
    .strip
end

class Hash
  # Returns a new hash and leaves the receiver alone. With `merge!` the receiver
  # kept every key it was ever merged with, so in .tasks/db.rake, where the same
  # main config is merged once per framework, a framework whose config.yaml does
  # not set a key got the value of the framework merged before it.
  def recursive_merge(hash)
    merge(hash) { |_, old, new| old.instance_of?(Hash) ? old.recursive_merge(new) : new }
  end
end
