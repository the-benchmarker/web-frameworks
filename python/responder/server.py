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

import responder
from starlette.datastructures import UploadFile

app = responder.API(sessions=False)


def fail(resp, status=400):
    resp.status_code = status


@app.route('/')
async def index(req, resp):
    resp.text = ''


@app.route('/user/{id}')
async def user(req, resp, *, id):
    if not valid_id(id):
        return fail(resp)
    resp.media = {'id': id}


@app.route('/user', methods=['POST'])
async def create_user(req, resp):
    resp.text = ''


@app.route('/serialization')
async def serialize(req, resp):
    try:
        seed = seed_from_query(req.url.query)
    except ValueError:
        return fail(resp)
    resp.media = [{'seed': seed} for _ in range(100)]


@app.route('/deserialization', methods=['POST'])
async def read_json(req, resp):
    if not json_type(req.headers.get('content-type')):
        return fail(resp, 415)
    if req.url.query:
        return fail(resp)
    try:
        resp.media = deserialize(await req.content)
    except (ValueError, TypeError, InvalidOperation, OverflowError):
        fail(resp)


@app.route('/upload', methods=['POST'])
async def upload(req, resp):
    if media_type(req.headers.get('content-type')) != 'multipart/form-data':
        return fail(resp, 415)
    form = await req._parsed_form()
    parts = [p for p in form.getlist('file') if not isinstance(p, UploadFile) or p.filename]
    if len(parts) != 1 or not isinstance(parts[0], UploadFile):
        return fail(resp)
    digest = hashlib.sha256()
    first = last = None
    while chunk := await parts[0].read(65536):
        if first is None:
            first = chunk[0]
        last = chunk[-1]
        digest.update(chunk)
    resp.media = {'first_byte': first, 'last_byte': last, 'checksum': digest.hexdigest()}
