from clastic import Application, Response, Route
from contract import from_werkzeug

def reply(route, request, id=None):
    status, headers, body = from_werkzeug(route, id, request)
    return Response(body, status=status, headers=headers)

def index(request): return reply('empty', request)
def user(request, id): return reply('user', request, id)
def create(request): return reply('empty', request)
def serialize(request): return reply('serialize', request)
def deserialize(request): return reply('deserialize', request)
def upload(request): return reply('upload', request)

app = Application([
    Route('/', index, methods=['GET']),
    Route('/user/<id>', user, methods=['GET']),
    Route('/user', create, methods=['POST']),
    Route('/serialization', serialize, methods=['GET']),
    Route('/deserialization', deserialize, methods=['POST']),
    Route('/upload', upload, methods=['POST']),
])
