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

from django.http import HttpResponse, JsonResponse


def index(request):
    return HttpResponse(status=200 if request.method == 'GET' else 405)


def get_user(request, id):
    if request.method != 'GET':
        return HttpResponse(status=405)
    if not valid_id(id):
        return HttpResponse(status=400)
    return JsonResponse({'id': id})


def create_user(request):
    return HttpResponse(status=200 if request.method == 'POST' else 405)


def serialize(request):
    if request.method != 'GET':
        return HttpResponse(status=405)
    try:
        seed = seed_from_query(request.META.get('QUERY_STRING', ''))
    except ValueError:
        return HttpResponse(status=400)
    return JsonResponse([{'seed': seed} for _ in range(100)], safe=False)


def read_json(request):
    if request.method != 'POST':
        return HttpResponse(status=405)
    if not json_type(request.META.get('CONTENT_TYPE')):
        return HttpResponse(status=415)
    if request.META.get('QUERY_STRING'):
        return HttpResponse(status=400)
    try:
        return JsonResponse(deserialize(request.body))
    except (ValueError, TypeError, InvalidOperation, OverflowError):
        return HttpResponse(status=400)


def upload(request):
    if request.method != 'POST':
        return HttpResponse(status=405)
    if media_type(request.META.get('CONTENT_TYPE')) != 'multipart/form-data':
        return HttpResponse(status=415)
    files = [f for f in request.FILES.getlist('file') if f.name]
    if len(files) != 1 or request.POST.getlist('file'):
        return HttpResponse(status=400)
    return JsonResponse(sample(files[0].chunks()))
from ninja import NinjaAPI

api = NinjaAPI()


@api.get('')
def ninja_index(request):
    return index(request)


@api.get('user/{id}')
def ninja_user(request, id: str):
    return get_user(request, id)


@api.post('user')
def ninja_create(request):
    return create_user(request)


@api.get('serialization')
def ninja_serialize(request):
    return serialize(request)


@api.post('deserialization')
def ninja_read(request):
    return read_json(request)


@api.post('upload')
def ninja_upload(request):
    return upload(request)
