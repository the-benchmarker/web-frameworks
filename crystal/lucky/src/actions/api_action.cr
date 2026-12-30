class Home::Index < Lucky::Action
  accepted_formats [:plain_text], default: :plain_text

  get "/" do
    Benchmark.empty(context)
    plain_text ""
  end
end

class Users::Create < Lucky::Action
  accepted_formats [:plain_text], default: :plain_text

  post "/user" do
    Benchmark.empty(context)
    plain_text ""
  end
end

class Users::Show < Lucky::Action
  accepted_formats [:plain_text, :json], default: :plain_text

  get "/user/:id" do
    body = Benchmark.user(context, route_params["id"])
    raw_json body, status: response.status_code
  end
end

class SerializationAction < Lucky::Action
  accepted_formats [:plain_text, :json], default: :plain_text

  get "/serialization" do
    body = Benchmark.serialization(context)
    raw_json body, status: response.status_code
  end
end

class DeserializationAction < Lucky::Action
  accepted_formats [:plain_text, :json], default: :plain_text

  post "/deserialization" do
    body = Benchmark.deserialization(context)
    raw_json body, status: response.status_code
  end
end

class UploadAction < Lucky::Action
  accepted_formats [:plain_text, :json], default: :plain_text

  post "/upload" do
    body = Benchmark.upload(context)
    raw_json body, status: response.status_code
  end
end
