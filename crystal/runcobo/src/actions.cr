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

  call do
    id = request.route_params["id"]?
    if id && Benchmark.valid_id?(id)
      render_json({id: id})
    else
      render_plain "", status_code: 400
    end
  end
end

class Serialization < BaseAction
  get "/serialization"

  call do
    if seed = Benchmark.seed(request.query)
      render_json(Array.new(100) { {seed: seed} })
    else
      render_plain "", status_code: 400
    end
  end
end

class Deserialization < BaseAction
  post "/deserialization"

  call do
    type = Benchmark.media_type(request)
    if !Benchmark.json_media_type?(type)
      render_plain "", status_code: 415
    elsif request.query
      render_plain "", status_code: 400
    elsif result = Benchmark.checksum(request.runcobo_input.body)
      render_json({count: 100, checksum: result})
    else
      render_plain "", status_code: 400
    end
  end
end

class Upload < BaseAction
  post "/upload"

  call do
    if Benchmark.media_type(request) != "multipart/form-data"
      render_plain "", status_code: 415
    elsif !Benchmark.valid_boundary?(request)
      render_plain "", status_code: 400
    else
      render_json(Benchmark.describe(upload("file").file))
    end
  end
end
