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

from litestar import Litestar, Request, Response, get, post
from litestar.datastructures import UploadFile
from litestar.exceptions import HTTPException


def fail(status=400):
    raise HTTPException(status_code=status)


@get('/')
async def index() -> Response:
    return Response(content=b'', media_type='text/plain')


@get('/user/{id:str}')
async def user(id: str) -> dict:
    if not valid_id(id):
        fail()
    return {'id': id}


@post('/user', status_code=200)
async def create_user() -> Response:
    return Response(content=b'', media_type='text/plain')


@get('/serialization')
async def serialize(request: Request) -> list:
    try:
        seed = seed_from_query(request.scope['query_string'].decode('ascii'))
    except (ValueError, UnicodeError):
        fail()
    return [{'seed': seed} for _ in range(100)]


@post('/deserialization', status_code=200)
async def read_json(request: Request) -> dict:
    if not json_type(request.headers.get('content-type')):
        fail(415)
    if request.scope['query_string']:
        fail()
    try:
        return deserialize(await request.body())
    except (ValueError, TypeError, InvalidOperation, OverflowError):
        fail()


@post('/upload', status_code=200)
async def upload(request: Request) -> dict:
    if media_type(request.headers.get('content-type')) != 'multipart/form-data':
        fail(415)
    try:
        form = await request.form()
        parts = [p for p in form.getall('file', []) if not isinstance(p, UploadFile) or p.filename]
        if len(parts) != 1 or not isinstance(parts[0], UploadFile):
            fail()
        file = parts[0]
        digest = hashlib.sha256()
        first = last = None
        while chunk := await file.read(65536):
            if first is None:
                first = chunk[0]
            last = chunk[-1]
            digest.update(chunk)
        return {'first_byte': first, 'last_byte': last, 'checksum': digest.hexdigest()}
    except (ValueError, KeyError):
        fail()
    finally:
        if 'form' in locals():
            for _, value in form.multi_items():
                if isinstance(value, UploadFile):
                    await value.close()


app = Litestar(route_handlers=[index, user, create_user, serialize, read_json, upload], openapi_config=None)
