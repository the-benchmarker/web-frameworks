"""Serve the six v2 benchmark routes with Django."""
import logging

logging.disable(logging.CRITICAL)

from django.http import HttpRequest, HttpResponse, JsonResponse
from django.views.decorators.http import require_GET, require_POST

from v2 import (
    compute_upload, is_json_media_type, is_multipart_form_data,
    media_type, parse_serialization_query, validate_boundary,
    validate_deserialization, validate_user_id,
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
    if validate_boundary(ct) is None:
        return HttpResponse(status=400)
    if "file" in request.POST:
        return HttpResponse(status=400)
    files = request.FILES.getlist("file")
    selected = [f for f in files if f.name]
    if len(selected) != 1:
        return HttpResponse(status=400)
    return JsonResponse(compute_upload(selected[0].read()))
