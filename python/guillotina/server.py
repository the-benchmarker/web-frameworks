from guillotina import configure
from guillotina.factory import make_app
from guillotina.interfaces import IApplication
from guillotina.response import Response
from contract import CaptureBody, from_scope

def reply(route, id=None):
    status, headers, body = from_scope(route, id)
    return Response(body=body, status=status, headers=headers)

@configure.service(method='GET', context=IApplication, permission='guillotina.Public')
async def index(context, request): return reply('empty')

@configure.service(method='GET', context=IApplication, permission='guillotina.Public', name='/user/{id}')
async def user(context, request): return reply('user', request.matchdict['id'])

@configure.service(method='POST', context=IApplication, permission='guillotina.Public', name='/user')
async def create(context, request): return reply('empty')

@configure.service(method='GET', context=IApplication, permission='guillotina.Public', name='/serialization')
async def serialize(context, request): return reply('serialize')

@configure.service(method='POST', context=IApplication, permission='guillotina.Public', name='/deserialization')
async def deserialize(context, request): return reply('deserialize')

@configure.service(method='POST', context=IApplication, permission='guillotina.Public', name='/upload')
async def upload(context, request): return reply('upload')

app = CaptureBody(make_app(settings={'applications': ['server']}))
