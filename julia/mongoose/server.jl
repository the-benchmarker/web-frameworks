using Pkg
Pkg.activate(pwd())

using Mongoose
using SHA

const EMPTY_OK = Response(200, Pair{String,String}[], "")

@inline function _valid_seed(s::String)::Bool
    ncodeunits(s) == 8 || return false
    @inbounds for i in 1:8
        b = codeunit(s, i)
        (UInt8('a') <= b <= UInt8('z')) || return false
    end
    return true
end

@inline function _valid_user_id(s::String)::Bool
    ncodeunits(s) == 8 || return false
    @inbounds for i in 1:8
        b = codeunit(s, i)
        (UInt8('0') <= b <= UInt8('9')) || return false
    end
    return true
end

function _is_json_media_type(ct::AbstractString)::Bool
    mt = lowercase(strip(first(split(ct, ';'; limit=2))))
    (mt == "application/json" || mt == "text/x-json" ||
     mt == "application/jsonrequest") && return true
    return endswith(mt, "+json") && occursin('/', mt)
end

@inline function _item_id(v)::Int
    if v isa Bool
        throw(BadRequestError("invalid id"))
    elseif v isa Integer
        (0 <= v <= 1_000_000) || throw(BadRequestError("id out of range"))
        return Int(v)
    elseif v isa AbstractFloat
        (isfinite(v) && isinteger(v) && 0 <= v <= 1_000_000) ||
            throw(BadRequestError("id out of range"))
        return Int(v)
    end
    throw(BadRequestError("invalid id"))
end

function _parse_deserialization(req::Request)::Response
    isempty(parsequery(req)) || throw(BadRequestError("query parameters not accepted"))
    _is_json_media_type(get(req.headers, "content-type", "")) ||
        throw(UnsupportedMediaTypeError("JSON Content-Type required"))
    obj = parsejson(req)
    obj isa AbstractDict || throw(BadRequestError("JSON object required"))
    items = get(obj, "items", nothing)
    items isa AbstractVector || throw(BadRequestError("items array required"))
    length(items) == 100 || throw(BadRequestError("items must have 100 entries"))
    checksum = 0
    for item in items
        item isa AbstractDict || throw(BadRequestError("item object required"))
        haskey(item, "id") || throw(BadRequestError("item id required"))
        checksum += _item_id(item["id"])
    end
    return json((count = 100, checksum = checksum))
end

function _upload_response(req::Request)::Response
    file = nothing
    for (name, value) in parsemultipart_parts(req)
        if name == "file" && value isa MultipartFile
            file = value
            break
        end
    end
    file === nothing && throw(BadRequestError("file field required"))
    data = file.data
    n = length(data)
    first_byte = n == 0 ? nothing : Int(data[1])
    last_byte = n == 0 ? nothing : Int(data[n])
    checksum = bytes2hex(sha256(data))
    return json((first_byte = first_byte, last_byte = last_byte, checksum = checksum))
end

function build_app()
    n = Threads.nthreads()
    app = n > 1 ? App(n - 1; max_body_bytes=1_048_576) :
                  App(; max_body_bytes=1_048_576)

    route!(app, :get, "/") do req
        EMPTY_OK
    end
    route!(app, :get, "/user/:id") do req, id
        _valid_user_id(id) || throw(BadRequestError("invalid user id"))
        json((id = id,))
    end
    route!(app, :post, "/user") do req
        EMPTY_OK
    end
    route!(app, :get, "/serialization") do req
        q = parsequery(req)
        (length(q) == 1 && haskey(q, "seed")) || throw(BadRequestError("invalid query"))
        seed = q["seed"]
        _valid_seed(seed) || throw(BadRequestError("invalid seed"))
        json([(seed = seed,) for _ in 1:100])
    end
    route!(app, :post, "/deserialization") do req
        _parse_deserialization(req)
    end
    route!(app, :post, "/upload") do req
        _upload_response(req)
    end
    return app
end

start!(build_app(); host = "0.0.0.0", port = 3000)
