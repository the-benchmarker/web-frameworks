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

import falcon


class Index:
    def on_get(self, req, resp):
        resp.status = falcon.HTTP_200


class CreateUser:
    def on_post(self, req, resp):
        resp.status = falcon.HTTP_200


def output(resp, value):
    resp.content_type = 'application/json'
    resp.text = json.dumps(value, separators=(',', ':'))


class User:
    def on_get(self, req, resp, id):
        if not valid_id(id):
            raise falcon.HTTPBadRequest()
        output(resp, {'id': id})


class Serialize:
    def on_get(self, req, resp):
        try:
            seed = seed_from_query(req.query_string)
        except ValueError:
            raise falcon.HTTPBadRequest()
        output(resp, [{'seed': seed} for _ in range(100)])


class Deserialize:
    def on_post(self, req, resp):
        if not json_type(req.content_type):
            raise falcon.HTTPUnsupportedMediaType()
        if req.query_string:
            raise falcon.HTTPBadRequest()
        try:
            output(resp, deserialize(req.bounded_stream.read()))
        except (ValueError, TypeError, InvalidOperation, OverflowError):
            raise falcon.HTTPBadRequest()


class Upload:
    def on_post(self, req, resp):
        if media_type(req.content_type) != 'multipart/form-data':
            raise falcon.HTTPUnsupportedMediaType()
        result = None
        try:
            for part in req.get_media():
                if part.name != 'file' or part.filename == '':
                    continue
                if part.filename is None or result is not None:
                    raise falcon.HTTPBadRequest()
                result = sample(iter(lambda: part.stream.read(65536), b''))
        except (ValueError, TypeError):
            raise falcon.HTTPBadRequest()
        if result is None:
            raise falcon.HTTPBadRequest()
        output(resp, result)


app = falcon.App()
for path, resource in [('/', Index()), ('/user', CreateUser()), ('/user/{id}', User()),
                       ('/serialization', Serialize()), ('/deserialization', Deserialize()), ('/upload', Upload())]:
    app.add_route(path, resource)
