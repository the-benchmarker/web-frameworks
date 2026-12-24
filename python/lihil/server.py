from lihil import Lihil, Route
from lihil.vendors import Response
from contract import CaptureBody, from_scope

root = Route()
user_route = root / 'user'

def reply(route, id=None):
    status, headers, body = from_scope(route, id)
    return Response(content=body, status_code=status, headers=headers)

@root.get
async def index(): return reply('empty')
@user_route.post
async def create(): return reply('empty')
@user_route.sub('/{id}').get
async def user(id: str): return reply('user', id)

serialize_route = root / 'serialization'
deserialize_route = root / 'deserialization'
upload_route = root / 'upload'
@serialize_route.get
async def serialize(): return reply('serialize')
@deserialize_route.post
async def deserialize(): return reply('deserialize')
@upload_route.post
async def upload(): return reply('upload')

app = CaptureBody(Lihil(root, user_route, serialize_route, deserialize_route, upload_route))
