"""Serve the six v2 benchmark routes with Clastic."""
import logging, sys

logging.disable(logging.CRITICAL)

from clastic import Application, render_basic
from v2 import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_serialization_query, validate_boundary,
    validate_deserialization, validate_user_id,
)

def index(request):
    return ""

def get_user(request, id):
    result = validate_user_id(id)
    if result is None:
        return "", 400
    return json_dumps(result).decode(), 200, {"Content-Type": "application/json"}

def create_user(request):
    return ""

def serialization(request):
    result = parse_serialization_query(request.params)
    if result is None:
        return "", 400
    return json_dumps(result).decode(), 200, {"Content-Type": "application/json"}

def deserialization(request):
    mt = media_type(request.headers.get("Content-Type", ""))
    if not is_json_media_type(mt):
        return "", 415
    if request.params:
        return "", 400
    result = validate_deserialization(request.body.read())
    if result is None:
        return "", 400
    return json_dumps(result).decode(), 200, {"Content-Type": "application/json"}

def upload(request):
    ct = request.headers.get("Content-Type", "")
    if not is_multipart_form_data(media_type(ct)):
        return "", 415
    if validate_boundary(ct) is None:
        return "", 400
    return "", 400

routes = [
    ("/", index, render_basic),
    ("/user/<id>", get_user, render_basic),
    ("/user", create_user, render_basic),
    ("/serialization", serialization, render_basic),
    ("/deserialization", deserialization, render_basic),
    ("/upload", upload, render_basic),
]

app = Application(routes)
