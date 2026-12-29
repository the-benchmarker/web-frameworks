"""Serve the six v2 benchmark routes with Micropie."""
import logging, sys

logging.disable(logging.CRITICAL)

from micropie import App, request, response
from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_serialization_query, validate_boundary,
    validate_deserialization, validate_user_id,
)

app = App()

@app.route("/", methods=["GET"])
async def index():
    return ""

@app.route("/user/<id>", methods=["GET"])
async def get_user(id: str):
    result = validate_user_id(id)
    if result is None:
        response.status = 400
        return ""
    response.content_type = "application/json"
    return json_dumps(result).decode()

@app.route("/user", methods=["POST"])
async def create_user():
    return ""

@app.route("/serialization", methods=["GET"])
async def serialization():
    result = parse_serialization_query(request.args)
    if result is None:
        response.status = 400
        return ""
    response.content_type = "application/json"
    return json_dumps(result).decode()

@app.route("/deserialization", methods=["POST"])
async def deserialization():
    mt = media_type(request.headers.get("Content-Type", ""))
    if not is_json_media_type(mt):
        response.status = 415
        return ""
    if request.args:
        response.status = 400
        return ""
    result = validate_deserialization(await request.body)
    if result is None:
        response.status = 400
        return ""
    response.content_type = "application/json"
    return json_dumps(result).decode()

@app.route("/upload", methods=["POST"])
async def upload():
    ct = request.headers.get("Content-Type", "")
    if not is_multipart_form_data(media_type(ct)):
        response.status = 415
        return ""
    if validate_boundary(ct) is None:
        response.status = 400
        return ""
    return "", 400
