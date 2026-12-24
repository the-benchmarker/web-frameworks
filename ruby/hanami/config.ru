require 'hanami/boot'
require_relative 'lib/middleware/request_validation'

use RequestValidation
run Hanami.app
