"""Serve the six v2 benchmark routes with Quart."""
import logging

logging.disable(logging.CRITICAL)

from quart import Quart, request, Response

from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_serialization_query, validate_boundary,
    validate_deserialization, validate_user_id,
)

app = Quart(__name__)


def _json(data: object, status: int = 200) -> Response:
    return Response(
        json_dumps(data).decode(),
        status=status,
        content_type="application/json",
    )


@app.get("/")
async def index() -> str:
    return ""


@app.get("/user/<user_id>")
async def user_info(user_id: str):
    result = validate_user_id(user_id)
    if result is None:
        return "", 400
    return _json(result)


@app.post("/user")
async def user() -> str:
    return ""


@app.get("/serialization")
async def serialization():
    result = parse_serialization_query(request.args)
    if result is None:
        return "", 400
    return _json(result)


@app.post("/deserialization")
async def deserialization():
    mt = media_type(request.headers.get("Content-Type"))
    if not is_json_media_type(mt):
        return "", 415
    if request.args:
        return "", 400
    result = validate_deserialization(await request.get_data())
    if result is None:
        return "", 400
    return _json(result)


@app.post("/upload")
async def upload():
    ct = request.headers.get("Content-Type", "")
    if not is_multipart_form_data(media_type(ct)):
        return "", 415
    if validate_boundary(ct) is None:
        return "", 400
    files = await request.files
    form = await request.form
    if form and "file" in form:
        return "", 400
    selected = [f for f in (files.getlist("file") if files else []) if f.filename]
    if len(selected) != 1:
        return "", 400
    return _json(compute_upload(selected[0].read()))
