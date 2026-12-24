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


from http import HTTPStatus

def result(route, id=None, query='', content_type='', body=b''):
    try:
        if route == 'empty':
            return 200, {}, b''
        if route == 'user':
            if not valid_id(id):
                return 400, {}, b''
            value = {'id': id}
        elif route == 'serialize':
            seed = seed_from_query(query)
            value = [{'seed': seed} for _ in range(100)]
        elif route == 'deserialize':
            if not json_type(content_type):
                return 415, {}, b''
            if query:
                return 400, {}, b''
            value = deserialize(body)
        else:
            return 404, {}, b''
        return 200, {'Content-Type': 'application/json'}, json.dumps(value, separators=(',', ':')).encode()
    except (ValueError, TypeError, UnicodeError, InvalidOperation, OverflowError):
        return 400, {}, b''

def read_wsgi(env):
    stream = env['wsgi.input']
    if env.get('wsgi.input_terminated'):
        return stream.read()
    length = env.get('CONTENT_LENGTH')
    return stream.read(int(length)) if length and length.isdecimal() else b''

def from_environ(route, id, env):
    return result(route, id, env.get('QUERY_STRING', ''), env.get('CONTENT_TYPE', ''),
                  read_wsgi(env) if route == 'deserialize' and json_type(env.get('CONTENT_TYPE')) else b'')

def file_result(content_type, files, fields):
    if media_type(content_type) != 'multipart/form-data':
        return 415, {}, b''
    try:
        from email.message import Message
        message = Message()
        message['Content-Type'] = content_type
        boundary = message.get_param('boundary')
        if not boundary or not re.fullmatch(r"[0-9A-Za-z'()+_,./:=? -]{1,70}", boundary) or boundary.endswith(' '):
            raise ValueError()
        selected = [f for f in files if f.filename]
        if len(selected) != 1 or fields:
            raise ValueError()
        stream = selected[0].stream
        value = sample(iter(lambda: stream.read(65536), b''))
        return 200, {'Content-Type': 'application/json'}, json.dumps(value, separators=(',', ':')).encode()
    except (ValueError, TypeError, OSError):
        return 400, {}, b''

def from_werkzeug(route, id, request):
    if route == 'upload':
        if media_type(request.content_type) != 'multipart/form-data':
            return 415, {}, b''
        return file_result(request.content_type, request.files.getlist('file'), request.form.getlist('file'))
    return result(route, id, request.query_string.decode('ascii', 'replace'), request.content_type,
                  request.get_data() if route == 'deserialize' and json_type(request.content_type) else b'')

def from_environ_upload(route, id, env):
    if route == 'upload':
        from werkzeug.wrappers import Request
        return from_werkzeug(route, id, Request(env))
    return from_environ(route, id, env)
