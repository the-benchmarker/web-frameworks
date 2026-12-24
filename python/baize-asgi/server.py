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

from baize.asgi import request_response, Router, Response, JSONResponse
from baize.datastructures import UploadFile
from baize.exceptions import MalformedMultipart


@request_response
async def index(request):
    if request.method != 'GET':
        return Response(405)
    return Response()


@request_response
async def user(request):
    if request.method != 'GET':
        return Response(405)
    value = request.path_params['id']
    if not valid_id(value):
        return Response(400)
    return JSONResponse({'id': value})


@request_response
async def create_user(request):
    return Response() if request.method == 'POST' else Response(405)


@request_response
async def serialize(request):
    if request.method != 'GET':
        return Response(405)
    try:
        seed = seed_from_query(request.get('query_string', b'').decode('ascii'))
    except (ValueError, UnicodeError):
        return Response(400)
    return JSONResponse([{'seed': seed} for _ in range(100)])


@request_response
async def read_json(request):
    if request.method != 'POST':
        return Response(405)
    if not json_type(request.headers.get('content-type')):
        return Response(415)
    if request.query_params:
        return Response(400)
    try:
        return JSONResponse(deserialize(await request.body))
    except (ValueError, TypeError, InvalidOperation, OverflowError):
        return Response(400)


@request_response
async def upload(request):
    if request.method != 'POST':
        return Response(405)
    if media_type(request.headers.get('content-type')) != 'multipart/form-data':
        return Response(415)
    try:
        form = await request.form
        parts = [p for p in form.getlist('file') if not isinstance(p, UploadFile) or p.filename]
        if len(parts) != 1 or not isinstance(parts[0], UploadFile):
            return Response(400)
        return JSONResponse(sample(iter(lambda: parts[0].read(65536), b'')))
    except (ValueError, MalformedMultipart):
        return Response(400)
    finally:
        await request.close()


app = Router(('/', index), ('/user', create_user), ('/user/{id}', user),
             ('/serialization', serialize), ('/deserialization', read_json), ('/upload', upload))
