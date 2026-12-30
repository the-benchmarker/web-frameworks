require 'rubygems' unless defined? Gem
require_relative 'app'

set :logging, false
set :method_override, false
set :dump_errors, false
set :show_exceptions, false
set :environment, :production

use Contract::UploadValidation
run Sinatra::Application
