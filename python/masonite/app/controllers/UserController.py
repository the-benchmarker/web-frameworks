from io import BytesIO
from masonite.controllers import Controller
from masonite.request import Request
from masonite.response import Response
from werkzeug.wrappers import Request as FormRequest
from contract import reply, file_reply, media_type


def read_body(env):
    stream = env['wsgi.input']
    if env.get('wsgi.input_terminated'):
        return stream.read()
    length = env.get('CONTENT_LENGTH')
    return stream.read(int(length)) if length and length.isdecimal() else b''


class UserController(Controller):
    def send(self, response, result):
        status, headers, body = result
        response.status(status)
        for key, value in headers.items():
            response.header(key, value)
        return body

    def index(self, response: Response):
        return self.send(response, reply('empty'))

    def show(self, request: Request, response: Response):
        return self.send(response, reply('user', id=request.param('id')))

    def create(self, response: Response):
        return self.send(response, reply('empty'))

    def serialize(self, request: Request, response: Response):
        return self.send(response, reply('serialize', query=request.environ.get('QUERY_STRING', '')))

    def deserialize(self, request: Request, response: Response):
        env = request.environ
        return self.send(response, reply('deserialize', query=env.get('QUERY_STRING', ''),
                                        content_type=env.get('contract.content_type'), body=env.get('contract.body', b'')))

    def upload(self, request: Request, response: Response):
        env = request.environ
        content_type = env.get('contract.content_type')
        if media_type(content_type) != 'multipart/form-data':
            return self.send(response, (415, {}, b''))
        form_env = env.copy()
        body = env.get('contract.body', b'')
        form_env.update({'CONTENT_TYPE': content_type, 'CONTENT_LENGTH': str(len(body)), 'wsgi.input': BytesIO(body)})
        form = FormRequest(form_env)
        try:
            files = [(f.filename, f.stream) for f in form.files.getlist('file')]
            result = file_reply(content_type, files, form.form.getlist('file'))
            return self.send(response, result)
        except (ValueError, OSError):
            return self.send(response, (400, {}, b''))
        finally:
            form.close()
