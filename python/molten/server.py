from contextvars import ContextVar
from io import BytesIO
from molten import App, Route, Response
from contract import from_environ_upload, HTTPStatus

environment = ContextVar('environment')

def capture(app):
    def wrapped(env, start_response):
        token = environment.set(env)
        try:
            yield from app(env, start_response)
        finally:
            environment.reset(token)
    return wrapped

def reply(route, id=None):
    status, headers, body = from_environ_upload(route, id, environment.get())
    return Response(f'{status} {HTTPStatus(status).phrase}', headers=headers, stream=BytesIO(body))

def index(): return reply('empty')
def user(id: str): return reply('user', id)
def create(): return reply('empty')
def serialize(): return reply('serialize')
def deserialize(): return reply('deserialize')
def upload(): return reply('upload')

app = capture(App(routes=[
    Route('/', index), Route('/user/{id}', user), Route('/user', create, method='POST'),
    Route('/serialization', serialize), Route('/deserialization', deserialize, method='POST'),
    Route('/upload', upload, method='POST'),
]))
