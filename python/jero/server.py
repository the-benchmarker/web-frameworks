from contextvars import ContextVar
from io import BytesIO
from multipart import MultipartParser, MultipartError
from jero import BaseApp, BytesResponse, Endpoint, Struct
from contract import reply, file_reply, boundary_from, media_type

current = ContextVar('request_metadata')


class Metadata:
    def __init__(self, app):
        self.app = app

    async def __call__(self, scope, receive, send):
        if scope['type'] != 'http':
            return await self.app(scope, receive, send)
        headers = dict(scope.get('headers', ()))
        token = current.set((scope.get('query_string', b'').decode('latin-1'),
                             headers.get(b'content-type', b'').decode('latin-1')))
        try:
            return await self.app(scope, receive, send)
        finally:
            current.reset(token)


def send(result):
    status, headers, body = result
    return BytesResponse(content=body, status_code=status, raw_headers=headers)


class UserPath(Struct):
    id: str


class Index(Endpoint, path="/"):
    async def get(self):
        return send(reply('empty'))


class User(Endpoint, path="/user/{id}"):
    async def get(self, path: UserPath):
        return send(reply('user', id=path.id))


class Create(Endpoint, path="/user"):
    async def post(self):
        return send(reply('empty'))


class Serialization(Endpoint, path="/serialization"):
    async def get(self):
        query, _ = current.get()
        return send(reply('serialize', query=query))


class Deserialization(Endpoint, path="/deserialization"):
    async def post(self, content: bytes):
        query, content_type = current.get()
        return send(reply('deserialize', query=query, content_type=content_type, body=content))


class Upload(Endpoint, path="/upload"):
    async def post(self, content: bytes):
        _, content_type = current.get()
        if media_type(content_type) != 'multipart/form-data':
            return send((415, {}, b''))
        try:
            parts = list(MultipartParser(BytesIO(content), boundary_from(content_type), strict=True))
            files = [(p.filename, BytesIO(p.raw)) for p in parts if p.name == 'file' and p.filename is not None]
            fields = [p for p in parts if p.name == 'file' and p.filename is None]
            return send(file_reply(content_type, files, fields))
        except (ValueError, MultipartError):
            return send((400, {}, b''))


class App(BaseApp):
    async def wire(self) -> None:
        for endpoint in (Index(), User(), Create(), Serialization(), Deserialization(), Upload()):
            self._include_endpoint(endpoint)


app = Metadata(App())
