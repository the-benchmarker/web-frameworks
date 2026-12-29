"""Serve the six v2 benchmark routes with Index.py."""
import logging, sys

logging.disable(logging.CRITICAL)

from indexpy import Index, request, response
from v2 import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_serialization_query, validate_boundary,
    validate_deserialization, validate_user_id,
)

app = Index()

@app.router.http("/", methods=["GET"])
async def homepage():
    return ""

@app.router.http("/user/{user_id}", methods=["GET"])
async def user():
    result = validate_user_id(request.path_params["user_id"])
    if result is None:
        response.status_code = 400
        return ""
    response.headers["Content-Type"] = "application/json"
    return json_dumps(result).decode()

@app.router.http("/user", methods=["POST"])
async def userinfo():
    return ""

@app.router.http("/serialization", methods=["GET"])
async def serialization():
    result = parse_serialization_query(request.query_params)
    if result is None:
        response.status_code = 400
        return ""
    response.headers["Content-Type"] = "application/json"
    return json_dumps(result).decode()

@app.router.http("/deserialization", methods=["POST"])
async def deserialization():
    mt = media_type(request.headers.get("Content-Type"))
    if not is_json_media_type(mt):
        response.status_code = 415
        return ""
    if request.query_params:
        response.status_code = 400
        return ""
    result = validate_deserialization(await request.body())
    if result is None:
        response.status_code = 400
        return ""
    response.headers["Content-Type"] = "application/json"
    return json_dumps(result).decode()

@app.router.http("/upload", methods=["POST"])
async def upload():
    ct = request.headers.get("Content-Type", "")
    if not is_multipart_form_data(media_type(ct)):
        response.status_code = 415
        return ""
    if validate_boundary(ct) is None:
        response.status_code = 400
        return ""
    form = await request.form()
    f = form.get("file") if form else None
    if not f or not getattr(f, "filename", None):
        response.status_code = 400
        return ""
    data = await f.read()
    response.headers["Content-Type"] = "application/json"
    return json_dumps(compute_upload(data)).decode()
