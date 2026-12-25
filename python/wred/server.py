import hashlib
import json
import re
from decimal import Decimal, InvalidOperation
from urllib.parse import parse_qsl


def media_type(value):
    return (value or '').split(';', 1)[0].strip().lower()


def json_type(value):
    media = media_type(value)
    return media in ('application/json', 'text/x-json', 'application/jsonrequest') or media.endswith('+json')


def valid_id(value):
    return isinstance(value, str) and re.fullmatch(r'[0-9]{8}', value) is not None


def seed_from_query(query):
    pairs = parse_qsl(query, keep_blank_values=True)
    if len(pairs) != 1 or pairs[0][0] != 'seed':
        raise ValueError('invalid query')
    seed = pairs[0][1]
    if not re.fullmatch(r'[a-z]{8}', seed):
        raise ValueError('invalid seed')
    return seed


def deserialize(raw):
    body = json.loads(raw, parse_float=Decimal, parse_constant=lambda _: None)
    if not isinstance(body, dict) or not isinstance(body.get('items'), list) or len(body['items']) != 100:
        raise ValueError('invalid items')
    checksum = 0
    for item in body['items']:
        value = item.get('id') if isinstance(item, dict) else None
        if isinstance(value, bool) or not isinstance(value, (int, Decimal)) or not 0 <= value <= 1000000 or value != int(value):
            raise ValueError('invalid id')
        checksum += int(value)
    return {'count': 100, 'checksum': checksum}


def sample(chunks):
    digest = hashlib.sha256()
    first = last = None
    for chunk in chunks:
        if chunk:
            if first is None:
                first = chunk[0]
            last = chunk[-1]
            digest.update(chunk)
    return {'first_byte': first, 'last_byte': last, 'checksum': digest.hexdigest()}


from email import policy
from email.parser import BytesParser
from contextvars import ContextVar

current_scope = ContextVar('current_scope')
current_body = ContextVar('current_body', default=b'')


def multipart(content_type, body):
    match = re.search(r'(?:^|;)\s*boundary=(?:"([^"]*)"|([^;\s]*))', content_type, re.I)
    boundary = (match.group(1) if match and match.group(1) is not None else match.group(2) if match else '')
    if not re.fullmatch(r"[0-9A-Za-z'()+_,./:=? -]{1,70}", boundary) or boundary.endswith(' '):
        raise ValueError('invalid boundary')
    message = BytesParser(policy=policy.default).parsebytes(
        b'Content-Type: ' + content_type.encode('latin-1') + b'\r\nMIME-Version: 1.0\r\n\r\n' + body)
    if not message.is_multipart() or message.defects:
        raise ValueError('invalid multipart')
    selected = None
    for part in message.iter_parts():
        if part.defects or part.is_multipart():
            raise ValueError('invalid part')
        name = part.get_param('name', header='content-disposition')
        if name != 'file':
            continue
        filename = part.get_param('filename', header='content-disposition')
        if filename == '':
            continue
        if filename is None or selected is not None:
            raise ValueError('invalid file')
        selected = part.get_payload(decode=True)
        if selected is None:
            raise ValueError('invalid file')
    if selected is None:
        raise ValueError('missing file')
    return sample([selected])


def contract(route, id=None, query='', content_type='', body=b''):
    try:
        if route == 'empty':
            return 200, {}, b''
        if route == 'user':
            if not valid_id(id):
                return 400, {}, b''
            result = {'id': id}
        elif route == 'serialize':
            seed = seed_from_query(query)
            result = [{'seed': seed} for _ in range(100)]
        elif route == 'deserialize':
            if not json_type(content_type):
                return 415, {}, b''
            if query:
                return 400, {}, b''
            result = deserialize(body)
        elif route == 'upload':
            if media_type(content_type) != 'multipart/form-data':
                return 415, {}, b''
            result = multipart(content_type, body)
        else:
            return 404, {}, b''
        return 200, {'Content-Type': 'application/json'}, json.dumps(result, separators=(',', ':')).encode()
    except (ValueError, TypeError, UnicodeError, InvalidOperation, OverflowError):
        return 400, {}, b''


class CaptureBody:
    """Expose the raw query and body to routers without a multipart parser."""
    def __init__(self, app):
        self.app = app

    async def __call__(self, scope, receive, send):
        if scope['type'] != 'http':
            return await self.app(scope, receive, send)
        scope_token = current_scope.set(scope)
        body_token = current_body.set(b'')
        try:
            if scope['method'] == 'POST' and scope['path'] in ('/deserialization', '/upload'):
                chunks = []
                while True:
                    message = await receive()
                    if message['type'] == 'http.disconnect':
                        return
                    chunks.append(message.get('body', b''))
                    if not message.get('more_body', False):
                        break
                current_body.set(b''.join(chunks))
                consumed = False
                original_receive = receive
                async def replay():
                    nonlocal consumed
                    if consumed:
                        return await original_receive()
                    consumed = True
                    return {'type': 'http.request', 'body': current_body.get(), 'more_body': False}
                receive = replay
            await self.app(scope, receive, send)
        finally:
            current_scope.reset(scope_token)
            current_body.reset(body_token)


def from_scope(route, id=None):
    scope = current_scope.get()
    headers = dict(scope.get('headers', []))
    return contract(route, id, scope.get('query_string', b'').decode('ascii', 'replace'),
                    headers.get(b'content-type', b'').decode('latin-1'), current_body.get())

from wred import App

routes = App()

def reply(route, id=None):
    status, headers, body = from_scope(route, id)
    return body, list(headers.items()), status

@routes.route("/")
async def index(request):
    return reply('empty')

@routes.route("/user/{id}")
async def user(request, id):
    return reply('user', id)

@routes.route("/user", methods=["POST"])
async def create(request):
    return reply('empty')

@routes.route("/serialization")
async def serialize(request):
    return reply('serialize')

@routes.route("/deserialization", methods=["POST"])
async def deserialize_request(request):
    return reply('deserialize')

@routes.route("/upload", methods=["POST"])
async def upload(request):
    return reply('upload')

app = CaptureBody(routes)
