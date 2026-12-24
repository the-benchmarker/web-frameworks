from nameko.web.handlers import http
from werkzeug.wrappers import Response
from contract import from_werkzeug

class HttpService:
    name = 'http_service'

    def reply(self, request, route, id=None):
        status, headers, body = from_werkzeug(route, id, request)
        return Response(body, status=status, headers=headers)

    @http('GET', '/')
    def index(self, request): return self.reply(request, 'empty')
    @http('GET', '/user/<id>')
    def user(self, request, id): return self.reply(request, 'user', id)
    @http('POST', '/user')
    def create(self, request): return self.reply(request, 'empty')
    @http('GET', '/serialization')
    def serialize(self, request): return self.reply(request, 'serialize')
    @http('POST', '/deserialization')
    def deserialize(self, request): return self.reply(request, 'deserialize')
    @http('POST', '/upload')
    def upload(self, request): return self.reply(request, 'upload')
