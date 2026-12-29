"""Serve the six v2 benchmark routes with Responder.

Responder wraps Starlette; the API instance is itself an ASGI app.
The Dockerfile entry point is `uvicorn server:app`, so the module-level
variable must be named `app`.
"""
import logging

logging.disable(logging.CRITICAL)

import responder
from v2 import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_multipart_file, serialization_response,
    validate_boundary, validate_deserialization, validate_user_id,
)

app = responder.API()


@app.route("/")
def index(req, resp):
    resp.text = ""


@app.route("/user/{id}")
def get_user(req, resp, *, id):
    result = validate_user_id(id)
    if result is None:
        resp.status_code = 400
        return
    resp.media = "application/json"
    resp.text = json_dumps(result).decode()


@app.route("/user", methods=["POST"])
def create_user(req, resp):
    resp.text = ""


@app.route("/serialization")
def serialization(req, resp):
    # req.params is a Starlette QueryDict (immutable multi-dict).
    params = req.params
    seed = params.get("seed")
    result = serialization_response(seed, len(params))
    if result is None:
        resp.status_code = 400
        return
    resp.media = "application/json"
    resp.text = json_dumps(result).decode()


@app.route("/deserialization", methods=["POST"])
async def deserialization(req, resp):
    mt = media_type(req.headers.get("Content-Type"))
    if not is_json_media_type(mt):
        resp.status_code = 415
        return
    if req.params:
        resp.status_code = 400
        return
    result = validate_deserialization(await req.content)
    if result is None:
        resp.status_code = 400
        return
    resp.media = "application/json"
    resp.text = json_dumps(result).decode()


@app.route("/upload", methods=["POST"])
async def upload(req, resp):
    ct = req.headers.get("Content-Type", "")
    if not is_multipart_form_data(media_type(ct)):
        resp.status_code = 415
        return
    boundary = validate_boundary(ct)
    if boundary is None:
        resp.status_code = 400
        return
    # Parse the raw body to avoid depending on responder's form internals.
    body = await req.content
    file_data = parse_multipart_file(body, boundary)
    if file_data is None:
        resp.status_code = 400
        return
    resp.media = "application/json"
    resp.text = json_dumps(compute_upload(file_data)).decode()
