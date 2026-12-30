# Guards the git symlinks (mode 120000) that share each language's .libs
# directory and sibling framework files into every framework build (see
# .tasks/with_libs.rb).
#
# These checks run against the git index, so they behave the same on every
# OS — including Windows checkouts with core.symlinks=false, where symlinks
# are plain-text files containing the target path. They catch two failure
# modes before they reach CI runners:
#
# 1. A symlink whose target no longer exists.
# 2. A symlink stub committed as a regular file (mode 100644) — what
#    `git add` produces on a Windows checkout with core.symlinks=false.
#    On a runner with real symlinks that file would silently contain the
#    target's path as text instead of the shared code.
#
# Targets are resolved both relative to the link's directory (how
# .tasks/with_libs.rb materializes them) and relative to the repository
# root (how .tasks/config.rake uses the readlink text of language-level
# engine Dockerfiles such as javascript/uwebsockets.Dockerfile).
require 'open3'

RSpec.describe 'git symlinks' do
  def index_entries
    @index_entries ||= `git ls-files -s`.lines.map do |line|
      meta, path = line.chomp.split("\t", 2)
      mode, hash, = meta.split(' ')
      { mode: mode, hash: hash, path: path }
    end
  end

  def blob_sizes
    @blob_sizes ||= begin
      hashes = index_entries.map { |entry| entry[:hash] }.join("\n")
      out, = Open3.capture2('git', 'cat-file', '--batch-check=%(objectname) %(objectsize)', stdin_data: hashes)
      out.lines.to_h do |line|
        name, size = line.split(' ')
        [name, size.to_i]
      end
    end
  end

  # Reads blob contents lockstep through a single `git cat-file --batch`
  # process: each hash is written and its response fully read before the
  # next write, so a full pipe buffer cannot deadlock the exchange.
  def read_blobs(hashes)
    blobs = {}
    IO.popen(%w[git cat-file --batch], 'r+') do |io|
      hashes.each do |hash|
        io.puts(hash)
        io.flush
        header = io.gets or break
        _name, type, size = header.split(' ')
        next unless type == 'blob'

        blobs[hash] = io.read(size.to_i)
        io.read(1) # batch protocol trailing LF
      end
    end
    blobs
  end

  # A path text resolves if it points to an existing file either relative to
# the given file's directory or relative to the repository root.
  def resolves?(text, from_path)
    File.exist?(File.expand_path(text, File.dirname(from_path))) ||
      File.exist?(File.expand_path(text, Dir.pwd))
  end

  def symlinks
    index_entries.select { |entry| entry[:mode] == '120000' }
  end

  it 'tracks symlinks to shared files' do
    expect(symlinks).not_to be_empty
  end

  it 'resolves every symlink target to an existing file' do
    blobs = read_blobs(symlinks.map { |entry| entry[:hash] })
    broken = symlinks.reject do |entry|
      resolves?(blobs[entry[:hash]].to_s.chomp, entry[:path])
    end
    expect(broken.map { |entry| entry[:path] }).to be_empty
  end

  it 'has no symlink stub committed as a regular file' do
    # A stub is a short single-line relative path; only small blobs can be
    # stubs, so larger files are never read.
    small = index_entries.select do |entry|
      entry[:mode] == '100644' && blob_sizes[entry[:hash]] && blob_sizes[entry[:hash]] < 200
    end
    blobs = read_blobs(small.map { |entry| entry[:hash] })
    stubs = small.select do |entry|
      text = blobs[entry[:hash]].to_s.chomp
      next false if text.include?("\n")
      next false unless text.match?(%r{\A(\.\./)*[\w.,@+-]+(/[\w.,@+-]+)*\z})

      resolves?(text, entry[:path])
    end
    expect(stubs.map { |entry| entry[:path] }).to be_empty
  end
end
