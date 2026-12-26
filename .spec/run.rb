require_relative 'support/http_helpers'
require_relative 'support/selection'

version = ContractSelection.version(language: ENV.fetch('LANGUAGE'), framework: ENV.fetch('FRAMEWORK'))

# Cucumber 12 probes the Windows console code page with `cmd /c chcp` when
# this variable is unset. On localized Windows installations, that output can
# contain bytes Ruby 4 cannot interpret as UTF-8, causing Cucumber to fail
# before it starts. The test output is UTF-8, so make the encoding explicit.
ENV['CUCUMBER_OUTPUT_ENCODING'] = 'UTF-8' if Gem.win_platform? && !ENV['CUCUMBER_OUTPUT_ENCODING']

# Loading support and steps explicitly keeps the version directories independent.
args = ['bundle', 'exec', 'cucumber', '--publish-quiet',
        '--require', File.join(__dir__, 'support'),
        '--require', File.join(__dir__, 'step_definitions')]
exec(*args, File.join(__dir__, version), *ARGV)
