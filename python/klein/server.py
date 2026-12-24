from klein import Klein
from contract import result, file_result, media_type
from werkzeug.formparser import parse_form_data
from io import BytesIO

app = Klein()

def reply(request, route, id=None):
    query = request.uri.partition(b'?')[2].decode('ascii', 'replace')
    content_type = request.getHeader('Content-Type') or ''
    body = request.content.read() if route == 'deserialize' else b''
    if route == 'upload':
        if media_type(content_type) != 'multipart/form-data':
            status, headers, data = 415, {}, b''
        else:
            env = {'REQUEST_METHOD': 'POST', 'CONTENT_TYPE': content_type,
                   'wsgi.input': request.content, 'wsgi.input_terminated': True}
            _, fields, files = parse_form_data(env, silent=True)
            status, headers, data = file_result(content_type, files.getlist('file'), fields.getlist('file'))
            for _, f in files.items(multi=True):
                f.close()
    else:
        status, headers, data = result(route, id, query, content_type, body)
    request.setResponseCode(status)
    for key, value in headers.items():
        request.setHeader(key, value)
    return data

@app.route('/', methods=['GET'])
def index(request): return reply(request, 'empty')
@app.route('/user/<string:id>', methods=['GET'])
def user(request, id): return reply(request, 'user', id)
@app.route('/user', methods=['POST'])
def create(request): return reply(request, 'empty')
@app.route('/serialization', methods=['GET'])
def serialize(request): return reply(request, 'serialize')
@app.route('/deserialization', methods=['POST'])
def deserialize(request): return reply(request, 'deserialize')
@app.route('/upload', methods=['POST'])
def upload(request): return reply(request, 'upload')
application = app.resource()
