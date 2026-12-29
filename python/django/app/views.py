"""Serve the six v2 benchmark routes with Django."""
import logging

logging.disable(logging.CRITICAL)

from django.http import HttpRequest, HttpResponse, JsonResponse
from django.views.decorators.http import require_GET, require_POST

from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data,
    media_type, parse_multipart_file, parse_serialization_query,
    validate_boundary, validate_deserialization, validate_user_id,
)

def _body(request: HttpRequest) -> bytes:
    """Read the full request body, including chunked bodies.

    Django's WSGI handler caps the input stream at CONTENT_LENGTH, which is
    absent for chunked requests, so request.body would be empty for them.
    WSGI servers that decode chunked bodies say so via wsgi.input_terminated.
    ASGI requests have no wsgi.input and request.body already works.
    """
    environ = request.META
    stream = environ.get("wsgi.input")
    if stream is None:
        return request.body
    if environ.get("wsgi.input_terminated"):
        return stream.read()
    length = environ.get("CONTENT_LENGTH", "")
    return stream.read(int(length)) if length.isdecimal() else b""

@require_GET
def index(request: HttpRequest) -> HttpResponse:
    return HttpResponse(status=200)

@require_GET
def user_info(request: HttpRequest, user_id: str) -> HttpResponse:
    result = validate_user_id(user_id)
    if result is None:
        return HttpResponse(status=400)
    return JsonResponse(result)

@require_POST
def user(request: HttpRequest) -> HttpResponse:
    return HttpResponse(status=200)

@require_GET
def serialization(request: HttpRequest) -> HttpResponse:
    result = parse_serialization_query(request.GET)
    if result is None:
        return HttpResponse(status=400)
    return JsonResponse(result, safe=False)

@require_POST
def deserialization(request: HttpRequest) -> HttpResponse:
    mt = media_type(request.headers.get("Content-Type"))
    if not is_json_media_type(mt):
        return HttpResponse(status=415)
    if request.GET:
        return HttpResponse(status=400)
    result = validate_deserialization(_body(request))
    if result is None:
        return HttpResponse(status=400)
    return JsonResponse(result)

@require_POST
def upload(request: HttpRequest) -> HttpResponse:
    ct = request.headers.get("Content-Type", "")
    if not is_multipart_form_data(media_type(ct)):
        return HttpResponse(status=415)
    boundary = validate_boundary(ct)
    if boundary is None:
        return HttpResponse(status=400)
    # Parse the raw body: Django's multipart parser needs Content-Length
    # (chunked bodies yield no files) and mis-splits boundary-like data.
    data = parse_multipart_file(_body(request), boundary)
    if data is None:
        return HttpResponse(status=400)
    return JsonResponse(compute_upload(data))
