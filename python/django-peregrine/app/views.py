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
    result = validate_deserialization(request.body)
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
    data = parse_multipart_file(request.body, boundary)
    if data is None:
        return HttpResponse(status=400)
    return JsonResponse(compute_upload(data))
