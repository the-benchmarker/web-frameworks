"""Serve the six v2 benchmark routes with Pyramid."""
import logging

logging.disable(logging.CRITICAL)

from pyramid.config import Configurator
from pyramid.response import Response

from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_serialization_query, validate_boundary,
    validate_deserialization, validate_user_id,
)

def _json(data: object, status: int = 200) -> Response:
    return Response(body=json_dumps(data), status=status, content_type="application/json")

def index(request) -> Response:
    return Response(status=200)

def user_info(request) -> Response:
    result = validate_user_id(request.matchdict["user_id"])
    if result is None:
        return Response(status=400)
    return _json(result)

def user(request) -> Response:
    return Response(status=200)

def serialization(request) -> Response:
    result = parse_serialization_query(request.GET)
    if result is None:
        return Response(status=400)
    return _json(result)

def deserialization(request) -> Response:
    mt = media_type(request.headers.get("Content-Type"))
    if not is_json_media_type(mt):
        return Response(status=415)
    if request.GET:
        return Response(status=400)
    result = validate_deserialization(request.body)
    if result is None:
        return Response(status=400)
    return _json(result)

def upload(request) -> Response:
    ct = request.headers.get("Content-Type", "")
    if not is_multipart_form_data(media_type(ct)):
        return Response(status=415)
    if validate_boundary(ct) is None:
        return Response(status=400)
    if "file" in request.POST and not hasattr(request.POST["file"], "file"):
        return Response(status=400)
    files = request.POST.getall("file")
    selected = [f for f in files if hasattr(f, "filename") and f.filename]
    if len(selected) != 1:
        return Response(status=400)
    return _json(compute_upload(selected[0].file.read()))

with Configurator() as config:
    config.add_route("index", "/", request_method="GET")
    config.add_route("user_info", "/user/{user_id}", request_method="GET")
    config.add_route("user", "/user", request_method="POST")
    config.add_route("serialization", "/serialization", request_method="GET")
    config.add_route("deserialization", "/deserialization", request_method="POST")
    config.add_route("upload", "/upload", request_method="POST")
    config.add_view(index, route_name="index")
    config.add_view(user_info, route_name="user_info")
    config.add_view(user, route_name="user")
    config.add_view(serialization, route_name="serialization")
    config.add_view(deserialization, route_name="deserialization")
    config.add_view(upload, route_name="upload")
    app = config.make_wsgi_app()
