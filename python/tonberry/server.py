from tonberry import create_app, expose, request, response
from contract import contract

async def reply(route, id=None):
    body = await request.get_body() if route in ('deserialize', 'upload') else b''
    query = (request.raw_query_string or b'').decode('ascii', 'replace')
    status, headers, data = contract(route, id, query, request.headers['content-type'] or '', body)
    response.status = status
    for key, value in headers.items():
        response.headers[key] = value
    return data

class Root:
    @expose.get
    async def index(self): return await reply('empty')
    @expose.get('user')
    async def user(self, id: str): return await reply('user', id)
    @expose.post('user')
    async def create(self): return await reply('empty')
    @expose.get
    async def serialization(self): return await reply('serialize')
    @expose.post
    async def deserialization(self): return await reply('deserialize')
    @expose.post
    async def upload(self): return await reply('upload')

app = create_app(root=Root)
