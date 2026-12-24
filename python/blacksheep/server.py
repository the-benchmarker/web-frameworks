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

from blacksheep import Application, Request, Response
from blacksheep.server.responses import json as json_response

app = Application()


def header(request):
    return (request.headers.get_first(b'content-type') or b'').decode('latin-1')


@app.router.get('/')
async def index():
    return Response(200)


@app.router.get('/user/:id')
async def user(id: str):
    if not valid_id(id):
        return Response(400)
    return json_response({'id': id})


@app.router.post('/user')
async def create_user():
    return Response(200)


@app.router.get('/serialization')
async def serialize(request: Request):
    query = request.query
    values = query.get('seed', [])
    if len(query) != 1 or len(values) != 1 or not re.fullmatch(r'[a-z]{8}', values[0]):
        return Response(400)
    return json_response([{'seed': values[0]} for _ in range(100)])


@app.router.post('/deserialization')
async def read_json(request: Request):
    if not json_type(header(request)):
        return Response(415)
    if request.query:
        return Response(400)
    try:
        return json_response(deserialize(await request.read()))
    except (ValueError, TypeError, InvalidOperation, OverflowError):
        return Response(400)


@app.router.post('/upload')
async def upload(request: Request):
    if media_type(header(request)) != 'multipart/form-data':
        return Response(415)
    result = None
    try:
        async for part in request.multipart_stream():
            if part.name != b'file' or part.file_name == b'':
                continue
            if part.file_name is None or result is not None:
                return Response(400)
            digest = hashlib.sha256()
            first = last = None
            async for chunk in part.stream():
                if chunk:
                    if first is None:
                        first = chunk[0]
                    last = chunk[-1]
                    digest.update(chunk)
            result = {'first_byte': first, 'last_byte': last, 'checksum': digest.hexdigest()}
    except (ValueError, TypeError):
        return Response(400)
    return json_response(result) if result is not None else Response(400)
