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

from pyramid.config import Configurator
from pyramid.response import Response
from pyramid.httpexceptions import HTTPBadRequest, HTTPUnsupportedMediaType


def output(value):
    return Response(json.dumps(value, separators=(',', ':')), content_type='application/json')


def index(request):
    return Response()


def user(request):
    id = request.matchdict['id']
    if not valid_id(id):
        raise HTTPBadRequest()
    return output({'id': id})


def serialize(request):
    try:
        seed = seed_from_query(request.query_string)
    except ValueError:
        raise HTTPBadRequest()
    return output([{'seed': seed} for _ in range(100)])


def read_json(request):
    if not json_type(request.content_type):
        raise HTTPUnsupportedMediaType()
    if request.query_string:
        raise HTTPBadRequest()
    try:
        return output(deserialize(request.body))
    except (ValueError, TypeError, InvalidOperation, OverflowError):
        raise HTTPBadRequest()


def upload(request):
    if media_type(request.content_type) != 'multipart/form-data':
        raise HTTPUnsupportedMediaType()
    try:
        parts = [p for p in request.POST.getall('file') if getattr(p, 'filename', None) != '']
        if len(parts) != 1 or not getattr(parts[0], 'filename', None):
            raise HTTPBadRequest()
        return output(sample(iter(lambda: parts[0].file.read(65536), b'')))
    except (ValueError, KeyError):
        raise HTTPBadRequest()


with Configurator() as config:
    for name, path, method, view in [
        ('index', '/', 'GET', index), ('create', '/user', 'POST', index),
        ('user', '/user/{id}', 'GET', user), ('serialize', '/serialization', 'GET', serialize),
        ('deserialize', '/deserialization', 'POST', read_json), ('upload', '/upload', 'POST', upload),
    ]:
        config.add_route(name, path, request_method=method)
        config.add_view(view, route_name=name)
    app = config.make_wsgi_app()
