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
from email.message import Message
from email.parser import BytesParser
from io import BytesIO
from urllib.parse import urlencode


def query_from_mapping(values):
    return urlencode([(key, value) for key, entry in values.items()
                      for value in (entry if isinstance(entry, list) else [entry])])


def reply(route, id=None, query='', content_type='', body=b''):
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


def boundary_from(content_type):
    message = Message()
    message['Content-Type'] = content_type or ''
    boundary = message.get_param('boundary')
    if not isinstance(boundary, str) or not re.fullmatch(r"[0-9A-Za-z'()+_,./:=? -]{1,70}", boundary) or boundary.endswith(' '):
        raise ValueError('invalid boundary')
    return boundary


def file_reply(content_type, files, text_fields=()):
    if media_type(content_type) != 'multipart/form-data':
        return 415, {}, b''
    try:
        boundary_from(content_type)
        selected = [(name, stream) for name, stream in files if name]
        if len(selected) != 1 or text_fields:
            raise ValueError('invalid file')
        stream = selected[0][1]
        value = sample(iter(lambda: stream.read(65536), b''))
        return 200, {'Content-Type': 'application/json'}, json.dumps(value, separators=(',', ':')).encode()
    except (ValueError, TypeError, OSError):
        return 400, {}, b''


def raw_upload(content_type, body):
    if media_type(content_type) != 'multipart/form-data':
        return 415, {}, b''
    try:
        boundary_from(content_type)
        message = BytesParser(policy=policy.default).parsebytes(
            b'Content-Type: ' + content_type.encode('latin-1') + b'\r\nMIME-Version: 1.0\r\n\r\n' + body)
        if not message.is_multipart() or message.defects:
            raise ValueError('invalid multipart')
        files, fields = [], []
        for part in message.iter_parts():
            if part.defects or part.is_multipart():
                raise ValueError('invalid part')
            if part.get_param('name', header='content-disposition') != 'file':
                continue
            filename = part.get_param('filename', header='content-disposition')
            if filename is None:
                fields.append(True)
            elif filename:
                files.append((filename, BytesIO(part.get_payload(decode=True))))
        return file_reply(content_type, files, fields)
    except (ValueError, TypeError, UnicodeError, OSError):
        return 400, {}, b''


def asgi_response(result):
    from jero import BytesResponse
    status, headers, body = result
    return BytesResponse(content=body, status_code=status, raw_headers=headers)
