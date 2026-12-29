"""Serve the six v2 benchmark routes with Emmett.

Emmett API notes (v2.7):
  - request.query_params  -> sdict of query params (synchronous)
  - await request.body    -> raw body bytes (property, not a method)
  - await request.files   -> sdict of file objects (property, not a method)
  - request.headers       -> dict-like headers
  - response.status       -> integer HTTP status
  - response.headers      -> dict-like: response.headers["Key"] = "value"
  - File objects have .filename, .content_type, .size, .read()
  - Cannot mix `await request.body` and `await request.files` in one request.
"""
import logging

logging.disable(logging.CRITICAL)

from emmett import App, request, response
from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, serialization_response, validate_boundary,
    validate_deserialization, validate_user_id,
)

app = App(__name__)
app.config.handle_static = False


@app.route("/", methods="get", output="bytes")
async def index():
    return b""


@app.route("/user/<any:id>", methods="get", output="str")
async def user_info(id):
    result = validate_user_id(id)
    if result is None:
        response.status = 400
        return ""
    response.headers["Content-Type"] = "application/json"
    return json_dumps(result).decode()


@app.route("/user", methods="post", output="bytes")
async def user():
    return b""


@app.route("/serialization", methods="get", output="str")
async def serialization():
    # request.query_params is an sdict; use .get() for safe access.
    qp = request.query_params
    seed = qp.get("seed") if hasattr(qp, "get") else getattr(qp, "seed", None)
    # Count total parameters for the exactly-one check.
    try:
        count = len(qp)
    except Exception:
        count = 1 if seed else 0
    result = serialization_response(seed, count)
    if result is None:
        response.status = 400
        return ""
    response.headers["Content-Type"] = "application/json"
    return json_dumps(result).decode()


@app.route("/deserialization", methods="post", output="str")
async def deserialization():
    mt = media_type(request.headers.get("Content-Type", ""))
    if not is_json_media_type(mt):
        response.status = 415
        return ""
    if request.query_params:
        response.status = 400
        return ""
    body = await request.body
    result = validate_deserialization(body)
    if result is None:
        response.status = 400
        return ""
    response.headers["Content-Type"] = "application/json"
    return json_dumps(result).decode()


@app.route("/upload", methods="post", output="str")
async def upload():
    ct = request.headers.get("Content-Type", "")
    if not is_multipart_form_data(media_type(ct)):
        response.status = 415
        return ""
    if validate_boundary(ct) is None:
        response.status = 400
        return ""
    # await request.files returns an sdict of file objects keyed by field name.
    files = await request.files
    f = files.get("file") if files else None
    if f is None or not getattr(f, "filename", None):
        response.status = 400
        return ""
    data = f.read()
    response.headers["Content-Type"] = "application/json"
    return json_dumps(compute_upload(data)).decode()
