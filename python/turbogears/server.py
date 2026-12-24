from tg import MinimalApplicationConfigurator, RestController, TGController, expose, request, response
from contract import from_environ_upload

def reply(route, id=None):
    status, headers, body = from_environ_upload(route, id, request.environ)
    response.status_int = status
    for key, value in headers.items():
        response.headers[key] = value
    return body

class UserController(RestController):
    @expose()
    def post(self): return reply('empty')
    @expose()
    def get_one(self, id): return reply('user', id)

class RootController(TGController):
    user = UserController()
    @expose()
    def index(self): return reply('empty')
    @expose()
    def serialization(self): return reply('serialize')
    @expose()
    def deserialization(self):
        if request.method != 'POST':
            response.status_int = 405
            return b''
        return reply('deserialize')
    @expose()
    def upload(self):
        if request.method != 'POST':
            response.status_int = 405
            return b''
        return reply('upload')

config = MinimalApplicationConfigurator()
config.update_blueprint({'root_controller': RootController()})
app = config.make_wsgi_app()
