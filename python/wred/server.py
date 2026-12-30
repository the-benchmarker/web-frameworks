import hashlib

from wred import App
from wred_multipart import multipart

app = App()
BAD_REQUEST = b'', [], 400
UNSUPPORTED_MEDIA = b'', [], 415


def media_type(value):
    return value.partition(';')[0].strip().lower()


@app.route('/')
@app.route('/user', methods=['POST'])
async def empty(request):
    return b''


@app.route('/user/{id}')
async def user(request, id):
    if not (len(id) == 8 and id.isascii() and id.isdigit()):
        return BAD_REQUEST
    return {'id': id}


@app.route('/serialization')
async def serialize(request):
    seed = request.query.get('seed', '')
    if len(request.query) != 1 or not (len(seed) == 8 and seed.isascii() and seed.isalpha() and seed.islower()):
        return BAD_REQUEST
    return [{'seed': seed}] * 100


@app.route('/deserialization', methods=['POST'])
async def deserialize(request):
    media = media_type(request.headers.get('content-type', ''))
    if media not in ('application/json', 'text/x-json', 'application/jsonrequest') and not media.endswith('+json'):
        return UNSUPPORTED_MEDIA
    if request.query:
        return BAD_REQUEST

    try:
        body = await request.json()
    except ValueError:
        return BAD_REQUEST

    items = body.get('items') if isinstance(body, dict) else None
    if not isinstance(items, list) or len(items) != 100:
        return BAD_REQUEST

    checksum = 0
    try:
        for item in items:
            value = item['id']
            if type(value) is not int and not (type(value) is float and value.is_integer()):
                return BAD_REQUEST
            if not 0 <= value <= 1_000_000:
                return BAD_REQUEST
            checksum += value
    except (KeyError, TypeError):
        return BAD_REQUEST
    return {'count': len(items), 'checksum': int(checksum)}


@app.route('/upload', methods=['POST'])
@multipart()
async def upload(request, form):
    files = form.getfiles('file')
    if len(files) != 1:
        return BAD_REQUEST

    digest = hashlib.sha256()
    first = last = None
    async for chunk in files[0].chunks():
        if first is None:
            first = chunk[0]
        last = chunk[-1]
        digest.update(chunk)
    return {'first_byte': first, 'last_byte': last, 'checksum': digest.hexdigest()}
