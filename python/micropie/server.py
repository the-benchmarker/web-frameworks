from micropie import App
from io import BytesIO
from contract import reply, raw_upload, file_reply, media_type


def send(result):
    status, headers, body = result
    return status, body, list(headers.items())


class Root(App):
    async def index(self):
        if self.request.scope['path'] != '/' or self.request.method != 'GET':
            return 404, b''
        return send(reply('empty'))

    async def user(self, id=None):
        path, method = self.request.scope['path'], self.request.method
        if path == '/user' and method == 'POST':
            return send(reply('empty'))
        if method == 'GET' and id is not None and path.count('/') == 2:
            return send(reply('user', id=id))
        return 404, b''

    async def serialization(self):
        if self.request.method != 'GET':
            return 404, b''
        return send(reply('serialize', query=self.request.scope['query_string'].decode('latin-1')))

    async def deserialization(self):
        if self.request.method != 'POST':
            return 404, b''
        scope = self.request.scope
        return send(reply('deserialize', query=scope['query_string'].decode('latin-1'),
                          content_type=self.request.headers.get('content-type'), body=scope['contract_body']))

    async def upload(self):
        if self.request.method != 'POST':
            return 404, b''
        content_type = self.request.headers.get('content-type')
        raw = self.request.scope['contract_body']
        checked = raw_upload(content_type, raw)
        if checked[0] != 200:
            return send(checked)
        file = self.request.files.get('file')
        if not file:
            return 400, b''
        queue = file['content']
        chunks = []
        while (chunk := await queue.get()) is not None:
            chunks.append(chunk)
        return send(file_reply(content_type, [(file['filename'], BytesIO(b''.join(chunks)))]))


class Capture:
    def __init__(self, app):
        self.app = app

    async def __call__(self, scope, receive, send):
        if scope['type'] == 'http' and scope.get('method') == 'POST' and scope.get('path') in ('/deserialization', '/upload'):
            chunks = []
            while True:
                message = await receive()
                if message['type'] == 'http.disconnect':
                    return
                chunks.append(message.get('body', b''))
                if not message.get('more_body', False):
                    break
            body = b''.join(chunks)
            scope = dict(scope, contract_body=body)
            if scope['path'] == '/deserialization':
                scope['body_parsed'] = True
            original_receive = receive
            sent = False

            async def replay():
                nonlocal sent
                if sent:
                    return await original_receive()
                sent = True
                return {'type': 'http.request', 'body': body, 'more_body': False}

            return await self.app(scope, replay, send)
        return await self.app(scope, receive, send)


app = Capture(Root(max_body_size=32 * 1024 * 1024))
