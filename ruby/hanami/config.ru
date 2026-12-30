require_relative 'contract'
require 'hanami/boot'

use Contract::RequestValidation
run Hanami.app
