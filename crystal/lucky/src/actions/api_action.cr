class Home::Index < Lucky::Action
  accepted_formats [:plain_text], default: :plain_text

  get "/" do
    plain_text ""
  end
end

class Users::Create < Lucky::Action
  accepted_formats [:plain_text], default: :plain_text

  post "/user" do
    plain_text ""
  end
end

class Users::Show < Lucky::Action
  accepted_formats [:plain_text, :json], default: :plain_text

  get "/user/:id" do
    body = BenchmarkV2.user(context, route_params["id"])
    raw_json body, status: response.status_code
  end
end
require "./benchmark_v2"


class SerializationAction < Lucky::Action
  accepted_formats [:plain_text, :json], default: :plain_text

  get "/serialization" do
    body = BenchmarkV2.serialization(context)
    raw_json body, status: response.status_code
  end
end

class DeserializationAction < Lucky::Action
  accepted_formats [:plain_text, :json], default: :plain_text

  post "/deserialization" do
    body = BenchmarkV2.deserialization(context)
    raw_json body, status: response.status_code
  end
end

class UploadAction < Lucky::Action
  accepted_formats [:plain_text, :json], default: :plain_text

  post "/upload" do
    body = BenchmarkV2.upload(context)
    raw_json body, status: response.status_code
  end
end
