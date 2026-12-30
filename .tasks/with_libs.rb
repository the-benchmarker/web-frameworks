# Runs a command with the symlinks of a framework directory replaced by real
# copies of their targets, then restores the original links — even when the
# command fails.
#
# Docker builds use the framework directory as context and cannot follow
# symlinks pointing outside of it, such as the links from framework
# directories to the language's .libs directory. On Windows, where
# core.symlinks=false checks symlinks out as plain-text files containing the
# target path, those stubs are materialized and restored the same way.
#
# Usage: ruby .tasks/with_libs.rb <framework-dir> -- <command...>

require 'fileutils'

def usage!
  abort "usage: ruby #{$PROGRAM_NAME} <framework-dir> -- <command...>"
end

directory = ARGV.shift or usage!
usage! unless ARGV.shift == '--'
command = ARGV
usage! if command.empty?

root = `git rev-parse --show-toplevel`.strip.tr('\\', '/')
abort 'not inside a git repository' if root.empty?

dir = File.expand_path(directory).tr('\\', '/')
relative = dir.delete_prefix("#{root}/")
abort "#{dir} is outside of the repository" if relative == dir

# Paths tracked by git as symlinks (mode 120000), whether they are checked
# out as real links or as plain-text stubs.
entries = Dir.chdir(root) do
  IO.popen(['git', 'ls-files', '-s', '-z', '--', relative], &:read).split("\0").filter_map do |entry|
    meta, path = entry.split("\t", 2)
    next unless meta.split(' ').first == '120000'

    absolute = File.join(root, path)
    if File.symlink?(absolute)
      { path: absolute, target: File.readlink(absolute), link: true }
    else
      # Read byte-exactly: text-mode I/O on Windows translates line endings,
      # which would leave the restored stub dirty in git.
      content = File.binread(absolute)
      # Checkouts with core.autocrlf can convert the stub's line ending to
      # CRLF; the link target is the path without its line ending.
      target = content.sub(/[\r\n]+\z/, '')
      # A genuine stub is a single line naming an existing file. Anything
      # else means an earlier run was interrupted while real content was
      # materialized in place of the stub; restore the stub from the git
      # blob rather than crashing later on a garbage path.
      if target.empty? || target =~ /[\r\n]/ || !File.exist?(File.expand_path(target, File.dirname(absolute)))
        sha = meta.split(' ')[1]
        healed = IO.popen(['git', 'cat-file', 'blob', sha]) { |io| io.binmode; io.read }
        if healed && !healed.empty? && healed != content
          File.binwrite(absolute, healed)
          puts "with_libs: #{path} held no valid symlink stub; restored it from the git blob"
          content = healed
          target = content.sub(/[\r\n]+\z/, '')
        end
      end
      { path: absolute, target: target, link: false, content: content }
    end
  end
end

materialized = []
begin
  entries.each do |entry|
    # Register first so the ensure block can restore even a failed copy.
    materialized << entry
    File.delete(entry[:path])
    source = File.expand_path(entry[:target], File.dirname(entry[:path]))
    FileUtils.cp(source, entry[:path])
  end

  system(*command)
ensure
  materialized.each do |entry|
    File.delete(entry[:path]) if File.exist?(entry[:path]) || File.symlink?(entry[:path])
    if entry[:link]
      File.symlink(entry[:target], entry[:path])
    else
      File.binwrite(entry[:path], entry[:content])
    end
  end
end

status = $?
exit(status ? status.exitstatus : 1)
