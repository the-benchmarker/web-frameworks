require 'json'
require 'yaml'

def changed_files
  JSON.parse(ENV.fetch('FILES'))
end

def language_for(path)
  path.split(File::SEPARATOR).first
end

def dockerfile?(path)
  File.basename(path).match?(/(?:^|\.)Dockerfile(?:\.|$)/i)
end

def language_shared_file?(path, language)
  parts = path.split(File::SEPARATOR)
  return false unless parts.first == language

  # Everything under the language's .libs directory is symlinked into each
  # framework's own build (see .tasks/with_libs.rb), so it is shared like
  # the language's Dockerfile and config.yaml.
  return true if parts.length >= 2 && parts[1] == '.libs'

  parts.length == 2 && (dockerfile?(path) || File.basename(path) == 'config.yaml')
end

def all_languages
  Dir.glob(File.join('*', 'config.yaml')).map { |path| language_for(path) }.sort
end

def all_frameworks(language)
  Dir.glob(File.join(language, '*', 'config.yaml')).map do |path|
    path.split(File::SEPARATOR)[1]
  end.sort
end

def frameworks_in_context(language, files)
  frameworks = all_frameworks(language)
  changed = files.map { |path| path.split(File::SEPARATOR, 3)[1] }.uniq
  # Files outside a framework directory can be shared by every build.
  return frameworks unless (changed - frameworks).empty?

  frameworks.select do |framework|
    config = File.join(language, framework, 'config.yaml')
    changed.include?(framework) || changed.include?(YAML.safe_load_file(config).dig('framework', 'source'))
  end
end

def selected_languages
  files = changed_files
  return all_languages if files.intersect?(%w[data.json data.min.json])

  files.filter_map do |path|
    language = language_for(path)
    next unless Dir.exist?(language)
    next if language.start_with?('.')

    language
  end.uniq.sort
end

def selected_frameworks(language)
  files = changed_files
  language_files = files.select { |path| language_for(path) == language }

  return all_frameworks(language) if files.intersect?(%w[data.json data.min.json])

  return all_frameworks(language) if language_files.any? do |path|
    language_shared_file?(path, language)
  end

  config = File.join(language, 'config.yaml')
  if File.file?(config) && YAML.safe_load_file(config).dig('language', 'build_context') == 'language'
    return frameworks_in_context(language, language_files)
  end

  # Each framework directory builds on its own, but an entry whose config
  # names a `source` symlinks that application's files into its own build
  # (see .tasks/with_libs.rb), so changing the source rebuilds the entries
  # that depend on it as well.
  changed = language_files.filter_map do |path|
    parts = path.split(File::SEPARATOR)
    next unless parts.length >= 3

    framework = parts[1]
    next unless File.exist?(File.join(language, framework, 'config.yaml'))

    framework
  end.uniq

  all_frameworks(language).select do |framework|
    next true if changed.include?(framework)

    config = File.join(language, framework, 'config.yaml')
    source = YAML.safe_load_file(config).dig('framework', 'source')
    !source.nil? && changed.include?(source)
  end
end

def matrix_for(language)
  rows = selected_frameworks(language).flat_map do |framework|
    file = File.join(language, framework, 'config.yaml')
    next [] unless File.exist?(file)

    # Skip v/vanilla_io_uring in CI: io_uring_setup/io_uring_enter are blocked by
    # Docker's default seccomp profile on the GitHub Actions runners, so the
    # server builds but never becomes HTTP-ready. The framework code is kept in
    # the tree; remove this line once io_uring is allowed under the CI sandbox.
    # See https://github.com/the-benchmarker/web-frameworks/issues/9467
    next [] if language == 'v' && framework == 'vanilla_io_uring'

    config = get_config_from(File.join(Dir.pwd, language, framework))
    engines = config.dig('framework', 'engines')

    unless engines && !engines.empty?
      warn "Configuration for #{language}/#{framework} is not correct"
      next []
    end

    engines.map do |engine|
      {
        language:,
        framework:,
        directory: File.join(language, framework),
        engine:
      }
    end
  end.uniq

  raise "CI matrix for #{language} exceeds 256 jobs (#{rows.length})" if rows.length > 256

  rows
end

namespace :ci do
  task :languages do
    puts({ include: selected_languages.map { |language| { language: } } }.to_json)
  end

  task :matrix do
    language = ENV.fetch('LANGUAGE')
    puts({ include: matrix_for(language) }.to_json)
  end
end
