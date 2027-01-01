"""Serve the six v2 benchmark routes with Veloce."""
import logging
import re
from urllib.parse import parse_qsl

logging.disable(logging.CRITICAL)

from veloce import Veloce, request, Response
from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_multipart_file, validate_boundary,
    validate_deserialization, validate_user_id,
)

ITEM_COUNT = 100

app = Veloce(__name__)


def _json(data: object, status: int = 200) -> Response:
    return Response(
        json_dumps(data).decode(),
        status=status,
        content_type="application/json",
    )


@app.get("/")
async def index():
    return ""


@app.get("/user/<id>")
async def get_user(id: str):
    result = validate_user_id(id)
    if result is None:
        return "", 400
    return _json(result)


@app.post("/user")
async def create_user():
    return ""


@app.get("/serialization")
async def serialization():
    raw_qs = request.environ.get("QUERY_STRING", "") if hasattr(request, "environ") else ""
    if not raw_qs:
        # Fallback to request.args
        args = request.args
        if len(args) != 1 or "seed" not in args:
            return "", 400
        seed = args["seed"]
    else:
        pairs = parse_qsl(raw_qs, keep_blank_values=True)
        if len(pairs) != 1 or pairs[0][0] != "seed":
            return "", 400
        seed = pairs[0][1]
    if not re.fullmatch("[a-z]{8}", seed):
        return "", 400
    return _json([{"seed": seed} for _ in range(ITEM_COUNT)])


@app.post("/deserialization")
async def deserialization():
    mt = media_type(request.headers.get("Content-Type", ""))
    if not is_json_media_type(mt):
        return "", 415
    raw_qs = request.environ.get("QUERY_STRING", "") if hasattr(request, "environ") else ""
    if raw_qs or request.args:
        return "", 400
    body = await request.get_body() if hasattr(request, "get_body") else request.body
    if isinstance(body, str):
        body = body.encode()
    result = validate_deserialization(body)
    if result is None:
        return "", 400
    return _json(result)


@app.post("/upload")
async def upload():
    ct = request.headers.get("Content-Type", "")
    if not is_multipart_form_data(media_type(ct)):
        return "", 415
    boundary = validate_boundary(ct)
    if boundary is None:
        return "", 400
    body = await request.get_body() if hasattr(request, "get_body") else request.body
    if isinstance(body, str):
        body = body.encode()
    data = parse_multipart_file(body, boundary)
    if data is None:
        return "", 400
    return _json(compute_upload(data))
