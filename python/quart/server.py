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

from quart import Quart, abort, jsonify, request

app = Quart(__name__)


@app.get('/')
async def index():
    return '', 200


@app.get('/user/<id>')
async def user(id):
    if not valid_id(id):
        abort(400)
    return jsonify(id=id)


@app.post('/user')
async def create_user():
    return '', 200


@app.get('/serialization')
async def serialize():
    try:
        seed = seed_from_query(request.query_string.decode('ascii'))
    except (ValueError, UnicodeError):
        abort(400)
    return jsonify([{'seed': seed} for _ in range(100)])


@app.post('/deserialization')
async def read_json():
    if not json_type(request.content_type):
        abort(415)
    if request.query_string:
        abort(400)
    try:
        return jsonify(deserialize(await request.get_data()))
    except (ValueError, TypeError, InvalidOperation, OverflowError):
        abort(400)


@app.post('/upload')
async def upload():
    if media_type(request.content_type) != 'multipart/form-data':
        abort(415)
    if not request.mimetype_params.get('boundary'):
        abort(400)
    uploads = await request.files
    fields = await request.form
    files = [f for f in uploads.getlist('file') if f.filename]
    if len(files) != 1 or fields.getlist('file'):
        abort(400)
    return jsonify(sample(iter(lambda: files[0].stream.read(65536), b'')))
