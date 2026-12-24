from indexpy import Index, request, JSONResponse, PlainTextResponse
from contract import CaptureBody, from_scope
import json

router = Index()

def reply(route, id=None):
    status, headers, body = from_scope(route, id)
    if headers:
        return JSONResponse(json.loads(body), status_code=status)
    return PlainTextResponse(body, status_code=status)

@router.router.http('/')
async def index(): return reply('empty')
@router.router.http('/user/{id}')
async def user(): return reply('user', request.path_params['id'])
@router.router.http('/user', methods=['POST'])
async def create(): return reply('empty')
@router.router.http('/serialization')
async def serialize(): return reply('serialize')
@router.router.http('/deserialization', methods=['POST'])
async def deserialize(): return reply('deserialize')
@router.router.http('/upload', methods=['POST'])
async def upload(): return reply('upload')

app = CaptureBody(router)
