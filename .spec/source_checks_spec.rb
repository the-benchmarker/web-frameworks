require 'fileutils'
require 'json'
require 'open3'
require 'tmpdir'

RSpec.describe 'source check selection' do
  around do |example|
    Dir.mktmpdir do |dir|
      Dir.chdir(dir) do
        FileUtils.ln_s(__dir__, '.spec')
        git('init', '--quiet')
        stage('untouched.py', 'old.go', 'app.rb')
        git('-c', 'user.name=Spec', '-c', 'user.email=spec@example.org', 'commit', '-qm', 'Base')
        example.run
      end
    end
  end

  def git(*)
    system('git', *, exception: true)
  end

  def stage(*paths)
    paths.each do |path|
      FileUtils.mkdir_p(File.dirname(path))
      FileUtils.touch(path)
    end
    git('add', '--', *paths)
  end

  def selected_languages
    output, status = Open3.capture2('bash', '.spec/source_checks.sh', 'HEAD')
    raise 'Source check selection failed' unless status.success?

    JSON.parse(output)
  end

  it 'ignores untouched sources, deletions and directories that look like files' do
    File.delete('old.go')
    stage('README.md', 'python/index.py/config.yaml', 'docs/example.js.md')
    expect(selected_languages).to be_empty
  end

  it 'selects only the languages with modified or renamed files' do
    File.write('app.rb', "# Change\n")
    git('mv', 'old.go', 'new.rs')
    expect(selected_languages).to contain_exactly('ruby', 'rust')
  end

  it 'runs each language once for a mixed contribution' do
    stage('Gemfile', 'app/config.ru', 'app/main.go', 'server/src/main.rs',
          'app/handler.pyi', 'script.mjs', 'web/route with spaces.ts')
    expect(selected_languages).to contain_exactly('go', 'javascript', 'python', 'ruby', 'rust')
  end
end
