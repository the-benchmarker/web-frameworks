"""Serve the six v2 benchmark routes with Klein."""
import logging, sys

logging.disable(logging.CRITICAL)

from urllib.parse import parse_qsl

from klein import Klein
from twisted.web import server as _server

from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_multipart_file, parse_serialization_query,
    validate_boundary, validate_deserialization, validate_user_id,
)

# Twisted parses multipart/urlencoded POST bodies itself before routing and
# disconnects with a bare 400 when its parser rejects the body (its
# email-based parser mishandles quoted boundaries). The v2 contract requires
# the handlers to validate the raw body instead, so disable that parsing.
_original_request_init = _server.Request.__init__


def _request_init_without_form_parsing(self, channel, *args, **kwargs):
    kwargs["parsePOSTFormSubmission"] = False
    _original_request_init(self, channel, *args, **kwargs)


_server.Request.__init__ = _request_init_without_form_parsing


def _raw_query(request):
    """Raw query string: twisted's request.args is built with parse_qs,
    which drops parameters written without '='."""
    uri = request.uri
    return uri.split(b"?", 1)[1].decode() if b"?" in uri else ""


def _read_body(request):
    """Read the whole request body from the start (twisted leaves the
    content file positioned at the end once form parsing is disabled)."""
    content = request.content
    if content is None:
        return b""
    content.seek(0)
    return content.read()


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
    pairs = parse_qsl(_raw_query(request), keep_blank_values=True)
    query = {}
    for key, value in pairs:
        query.setdefault(key, []).append(value)
    result = parse_serialization_query(query)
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
    if _raw_query(request):
        request.setResponseCode(400)
        return b""
    result = validate_deserialization(_read_body(request))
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
    file_data = parse_multipart_file(_read_body(request), boundary)
    if file_data is None:
        request.setResponseCode(400)
        return b""
    request.setHeader(b"Content-Type", b"application/json")
    return json_dumps(compute_upload(file_data))

application = app.resource
