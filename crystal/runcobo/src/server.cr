require "runcobo"
ENV["SKIP_LOG"] = "true"

class UserIdContract < RequestValidation::Contract
  schema do
    required :id, Int32
  end
end

class Home::Index < BaseAction
  get "/"

  call do
    render_plain ""
  end
end

class Users::CreateUser < BaseAction
  post "/user"

  call do
    render_plain ""
  end
end

class Users::ShowUser < BaseAction
  get "/user/:id"
  url UserIdContract

  call do
    render_plain input.id.to_s
  end
end

Fiber::ExecutionContext.default.resize(maximum: System.cpu_count)
Runcobo.start(reuse_port: true)
