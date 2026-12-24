from panther import Panther
from panther.app import API
from panther.request import Request
from panther.response import Response
from contract import contract

async def reply(request, route, id=None):
    scope = request.scope
    body = await request.read_body() if route in ('deserialize', 'upload') else b''
    headers = dict(scope.get('headers', []))
    status, output_headers, data = contract(route, id, scope.get('query_string', b'').decode('ascii', 'replace'),
                                           headers.get(b'content-type', b'').decode('latin-1'), body)
    return Response(data=data, status_code=status, headers=output_headers)

@API(methods=['GET'])
async def index(request: Request): return await reply(request, 'empty')
@API(methods=['GET'])
async def user(request: Request, id: str): return await reply(request, 'user', id)
@API(methods=['POST'])
async def create(request: Request): return await reply(request, 'empty')
@API(methods=['GET'])
async def serialize(request: Request): return await reply(request, 'serialize')
@API(methods=['POST'])
async def deserialize(request: Request): return await reply(request, 'deserialize')
@API(methods=['POST'])
async def upload(request: Request): return await reply(request, 'upload')

urls = {'/': index, '/user/<id>': user, '/user': create, '/serialization': serialize,
        '/deserialization': deserialize, '/upload': upload}
app = Panther(__name__, configs=__name__, urls=urls)
