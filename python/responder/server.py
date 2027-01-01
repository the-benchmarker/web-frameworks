"""Serve the six v2 benchmark routes with Responder.

Responder wraps Starlette; the API instance is itself an ASGI app.
The Dockerfile entry point is `uvicorn server:app`, so the module-level
variable must be named `app`.
"""
import logging

logging.disable(logging.CRITICAL)

import responder
from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_multipart_file, serialization_response,
    validate_boundary, validate_deserialization, validate_user_id,
)

# gzip must stay off: the v2 contract forbids Content-Encoding on responses.
app = responder.API(gzip=False)


@app.route("/")
def index(req, resp):
    resp.text = ""


@app.route("/user/{id}")
def get_user(req, resp, *, id):
    result = validate_user_id(id)
    if result is None:
        resp.status_code = 400
        return
    # responder serializes resp.media as JSON (Content-Type: application/json).
    resp.media = result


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
    resp.media = result


@app.route("/deserialization", methods=["POST"])
async def deserialization(req, resp):
    # Always consume the body first: returning early without reading it
    # resets chunked connections before the client finishes sending.
    body = await req.content
    mt = media_type(req.headers.get("Content-Type"))
    if not is_json_media_type(mt):
        resp.status_code = 415
        return
    if req.params:
        resp.status_code = 400
        return
    result = validate_deserialization(body)
    if result is None:
        resp.status_code = 400
        return
    resp.media = result


@app.route("/upload", methods=["POST"])
async def upload(req, resp):
    # Always consume the body first (see deserialization above).
    body = await req.content
    ct = req.headers.get("Content-Type", "")
    if not is_multipart_form_data(media_type(ct)):
        resp.status_code = 415
        return
    boundary = validate_boundary(ct)
    if boundary is None:
        resp.status_code = 400
        return
    # Parse the raw body to avoid depending on responder's form internals.
    file_data = parse_multipart_file(body, boundary)
    if file_data is None:
        resp.status_code = 400
        return
    resp.media = compute_upload(file_data)
