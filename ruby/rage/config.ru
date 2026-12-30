require_relative 'config/application'
require_relative 'contract'

use Contract::RequestValidation
run Rage.application
