from emmett import App, request, response
from contract import reply, file_reply, media_type, query_from_mapping

app = App(__name__)
app.config.handle_static = False


def send(result):
    status, headers, body = result
    response.status = status
    for key, value in headers.items():
        response.headers[key] = value
    return body


@app.route("/", output="bytes")
async def index():
    return send(reply('empty'))


@app.route("/user/<any:id>", output="bytes")
async def user_info(id):
    return send(reply('user', id=id))


@app.route("/user", methods="post", output="bytes")
async def create_user():
    return send(reply('empty'))


@app.route("/serialization", output="bytes")
async def serialize():
    return send(reply('serialize', query=query_from_mapping(request.query_params)))


@app.route("/deserialization", methods="post", output="bytes")
async def deserialize():
    return send(reply('deserialize', query=query_from_mapping(request.query_params),
                      content_type=request.headers.get('content-type'), body=await request.body))


@app.route("/upload", methods="post", output="bytes")
async def upload():
    content_type = request.headers.get('content-type')
    if media_type(content_type) != 'multipart/form-data':
        return send((415, {}, b''))
    files = await request.files
    fields = await request.body_params
    entries = files.get('file', [])
    if not isinstance(entries, list):
        entries = [entries]
    text = fields.get('file', [])
    return send(file_reply(content_type, [(f.filename, f) for f in entries], text))
