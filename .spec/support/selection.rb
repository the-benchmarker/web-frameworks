require 'yaml'

module ContractSelection
  def self.arguments(language:, framework:, root: HttpHelpers::ROOT)
    config = YAML.safe_load_file(File.join(root, language, framework, 'config.yaml'))
    version = config.fetch('specs', 'v2')
    raise ArgumentError, 'specs must be v1 or v2' unless %w[v1 v2].include?(version)

    args = [File.join(root, '.spec', version)]
    args.push('--tags', 'not @deep_routing') if version == 'v2' && !config['deep_routing']
    args
  end
end
