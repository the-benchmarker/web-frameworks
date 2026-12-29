"""Serve the six v2 benchmark routes with Klein."""
import logging, sys

logging.disable(logging.CRITICAL)

from klein import Klein
from v2 import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_multipart_file, parse_serialization_query,
    validate_boundary, validate_deserialization, validate_user_id,
)

app = Klein()

@app.route("/", methods=["GET"])
def index(request):
    return b""

@app.route("/user/<user_id>", methods=["GET"])
def user_info(request, user_id):
    result = validate_user_id(user_id)
    if result is None:
        request.setResponseCode(400)
        return b""
    request.setHeader(b"Content-Type", b"application/json")
    return json_dumps(result)

@app.route("/user", methods=["POST"])
def user(request):
    return b""

@app.route("/serialization", methods=["GET"])
def serialization(request):
    result = parse_serialization_query(request.args)
    if result is None:
        request.setResponseCode(400)
        return b""
    request.setHeader(b"Content-Type", b"application/json")
    return json_dumps(result)

@app.route("/deserialization", methods=["POST"])
def deserialization(request):
    ct = request.getHeader(b"Content-Type")
    mt = media_type(ct.decode() if ct else "")
    if not is_json_media_type(mt):
        request.setResponseCode(415)
        return b""
    if request.args:
        request.setResponseCode(400)
        return b""
    result = validate_deserialization(request.content.read())
    if result is None:
        request.setResponseCode(400)
        return b""
    request.setHeader(b"Content-Type", b"application/json")
    return json_dumps(result)

@app.route("/upload", methods=["POST"])
def upload(request):
    ct = request.getHeader(b"Content-Type")
    ct_str = ct.decode() if ct else ""
    if not is_multipart_form_data(media_type(ct_str)):
        request.setResponseCode(415)
        return b""
    boundary = validate_boundary(ct_str)
    if boundary is None:
        request.setResponseCode(400)
        return b""
    # Klein/Twisted does not parse multipart natively; parse the raw body.
    file_data = parse_multipart_file(request.content.read(), boundary)
    if file_data is None:
        request.setResponseCode(400)
        return b""
    request.setHeader(b"Content-Type", b"application/json")
    return json_dumps(compute_upload(file_data))

application = app.resource
