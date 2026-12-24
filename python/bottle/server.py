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

from bottle import Bottle, HTTPError, HTTPResponse, request, response

app = Bottle()


def output(value):
    response.content_type = 'application/json'
    return json.dumps(value, separators=(',', ':'))


@app.get('/')
def index():
    return ''


@app.get('/user/<id>')
def user(id):
    if not valid_id(id):
        raise HTTPError(400)
    return output({'id': id})


@app.post('/user')
def create_user():
    return ''


@app.get('/serialization')
def serialize():
    try:
        seed = seed_from_query(request.query_string)
    except ValueError:
        raise HTTPError(400)
    return output([{'seed': seed} for _ in range(100)])


@app.post('/deserialization')
def read_json():
    if not json_type(request.content_type):
        raise HTTPError(415)
    if request.query_string:
        raise HTTPError(400)
    try:
        return output(deserialize(request.body.read()))
    except (ValueError, TypeError, InvalidOperation, OverflowError):
        raise HTTPError(400)


@app.post('/upload')
def upload():
    if media_type(request.content_type) != 'multipart/form-data' or not re.search(r';\s*boundary=', request.content_type, re.I):
        raise HTTPError(415 if media_type(request.content_type) != 'multipart/form-data' else 400)
    files = [f for f in request.files.getall('file') if f.raw_filename]
    if len(files) != 1 or request.forms.getall('file'):
        raise HTTPError(400)
    return output(sample(iter(lambda: files[0].file.read(65536), b'')))


if __name__ == '__main__':
    import sys
    options = {'quiet': True, 'host': '0.0.0.0', 'port': sys.argv[1]}
    if len(sys.argv) > 2:
        options['server'] = sys.argv[2]
    app.run(**options)
