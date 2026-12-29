"""Serve the six v2 benchmark routes with Django Ninja."""
import logging

logging.disable(logging.CRITICAL)

from django.http import HttpRequest, HttpResponse, JsonResponse
from ninja import NinjaAPI

from .benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data,
    media_type, parse_multipart_file, parse_serialization_query,
    validate_boundary, validate_deserialization, validate_user_id,
)

api = NinjaAPI()


@api.get("")
def index(request: HttpRequest) -> HttpResponse:
    return HttpResponse(status=200)


@api.get("user/{id}")
def user_info(request: HttpRequest, id: str) -> HttpResponse:
    result = validate_user_id(id)
    if result is None:
        return HttpResponse(status=400)
    return JsonResponse(result)


@api.post("user")
def user(request: HttpRequest) -> HttpResponse:
    return HttpResponse(status=200)


@api.get("serialization")
def serialization(request: HttpRequest) -> HttpResponse:
    result = parse_serialization_query(request.GET)
    if result is None:
        return HttpResponse(status=400)
    return JsonResponse(result, safe=False)


@api.post("deserialization")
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


@api.post("upload")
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
