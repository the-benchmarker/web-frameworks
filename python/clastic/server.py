"""Serve the six v2 benchmark routes with Clastic."""
import logging

logging.disable(logging.CRITICAL)

from werkzeug.wrappers import Response

from clastic import Application, Route
from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_serialization_query, validate_boundary,
    validate_deserialization, validate_user_id,
)


def _empty(status=200):
    return Response(b"", status=status)


def _json(data, status=200):
    return Response(json_dumps(data), status=status, content_type="application/json")


def index(request):
    return _empty()


def get_user(request, id):
    result = validate_user_id(id)
    if result is None:
        return _empty(400)
    return _json(result)


def create_user(request):
    return _empty()


def serialization(request):
    result = parse_serialization_query(request.args)
    if result is None:
        return _empty(400)
    return _json(result)


def deserialization(request):
    mt = media_type(request.headers.get("Content-Type"))
    if not is_json_media_type(mt):
        return _empty(415)
    if request.args:
        return _empty(400)
    result = validate_deserialization(request.get_data())
    if result is None:
        return _empty(400)
    return _json(result)


def upload(request):
    ct = request.headers.get("Content-Type", "")
    if not is_multipart_form_data(media_type(ct)):
        return _empty(415)
    if validate_boundary(ct) is None:
        return _empty(400)
    files = request.files.getlist("file")
    # A text field named "file" cannot supply the file.
    if "file" in request.form:
        return _empty(400)
    # Filter out unselected file inputs (empty filename).
    selected = [f for f in files if f.filename]
    if len(selected) != 1:
        return _empty(400)
    return _json(compute_upload(selected[0].read()))


routes = [
    Route("/", index, methods=["GET"]),
    Route("/user/<id>", get_user, methods=["GET"]),
    Route("/user", create_user, methods=["POST"]),
    Route("/serialization", serialization, methods=["GET"]),
    Route("/deserialization", deserialization, methods=["POST"]),
    Route("/upload", upload, methods=["POST"]),
]

app = Application(routes)
