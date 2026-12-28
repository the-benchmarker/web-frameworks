source "https://rubygems.org"

gem "activesupport"
gem "bigdecimal"
gem "dotenv"
gem "kramdown"
gem "mustache"
gem "net-ssh", "~> 7.3"
gem "pg"
gem "rake"
gem "shellwords"
# Ruby 4 no longer bundles fiddle; net-ssh's Pageant support needs it on Windows.
gem "fiddle", platforms: :windows
# Ruby 4 no longer bundles win32ole; sys-uname needs it on Windows.
gem "win32ole", platforms: :windows

group :development, :test do
  gem "cucumber"
  gem "rspec"
  gem "rubocop", require: false
  gem "rubocop-rake", require: false
  gem "rubocop-rspec", require: false
end
