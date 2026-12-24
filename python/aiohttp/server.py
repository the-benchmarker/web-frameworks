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

from aiohttp import web
from aiohttp.multipart import BodyPartReader

routes = web.RouteTableDef()


@routes.get('/')
async def index(request):
    return web.Response()


@routes.get('/user/{id}')
async def user(request):
    value = request.match_info['id']
    if not valid_id(value):
        raise web.HTTPBadRequest()
    return web.json_response({'id': value})


@routes.post('/user')
async def create_user(request):
    return web.Response()


@routes.get('/serialization')
async def serialize(request):
    try:
        seed = seed_from_query(request.rel_url.raw_query_string)
    except ValueError:
        raise web.HTTPBadRequest()
    return web.json_response([{'seed': seed} for _ in range(100)])


@routes.post('/deserialization')
async def read_json(request):
    if not json_type(request.headers.get('Content-Type')):
        raise web.HTTPUnsupportedMediaType()
    if request.query_string:
        raise web.HTTPBadRequest()
    try:
        return web.json_response(deserialize(await request.read()))
    except (ValueError, TypeError, InvalidOperation, OverflowError):
        raise web.HTTPBadRequest()


@routes.post('/upload')
async def upload(request):
    if media_type(request.headers.get('Content-Type')) != 'multipart/form-data':
        raise web.HTTPUnsupportedMediaType()
    result = None
    try:
        reader = await request.multipart()
        while part := await reader.next():
            if not isinstance(part, BodyPartReader):
                raise ValueError('nested multipart')
            if part.name != 'file' or part.filename == '':
                await part.release()
                continue
            if part.filename is None or result is not None:
                raise ValueError('invalid file')
            digest = hashlib.sha256()
            first = last = None
            while chunk := await part.read_chunk():
                if first is None:
                    first = chunk[0]
                last = chunk[-1]
                digest.update(chunk)
            result = {'first_byte': first, 'last_byte': last, 'checksum': digest.hexdigest()}
    except (ValueError, AssertionError, KeyError):
        raise web.HTTPBadRequest()
    if result is None:
        raise web.HTTPBadRequest()
    return web.json_response(result)


async def app():
    application = web.Application(client_max_size=0)
    application.add_routes(routes)
    return application


if __name__ == '__main__':
    import sys
    web.run_app(app(), port=int(sys.argv.pop()) or 3000, access_log=None, print=None)
