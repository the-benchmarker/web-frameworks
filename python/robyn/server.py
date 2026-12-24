from urllib.parse import urlencode
from robyn import Robyn, Response
from contract import contract

app = Robyn(__file__)

def reply(request, route, id=None):
    query = urlencode(request.query_params.multi_items())
    body = request.body
    if isinstance(body, str):
        body = body.encode()
    status, headers, data = contract(route, id, query, request.headers.get('content-type'), body)
    return Response(status_code=status, headers=headers, description=data)

@app.get('/')
async def index(request): return reply(request, 'empty')
@app.get('/user/:id')
async def user(request): return reply(request, 'user', request.path_params['id'])
@app.post('/user')
async def create(request): return reply(request, 'empty')
@app.get('/serialization')
async def serialize(request): return reply(request, 'serialize')
@app.post('/deserialization')
async def deserialize(request): return reply(request, 'deserialize')
@app.post('/upload')
async def upload(request): return reply(request, 'upload')

if __name__ == '__main__':
    app.start(host='0.0.0.0', port=3000)
