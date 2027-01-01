"""Serve the six v2 benchmark routes with Panther."""
import logging
import re
from urllib.parse import parse_qsl

logging.disable(logging.CRITICAL)

from panther import Panther
from panther.response import Response
from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_multipart_file, validate_boundary,
    validate_deserialization, validate_user_id,
)

ITEM_COUNT = 100

app = Panther(__name__)


def _json(data: object, status_code: int = 200) -> Response:
    return Response(
        data=json_dumps(data).decode(),
        status_code=status_code,
        headers={"Content-Type": "application/json"},
    )


def _empty(status_code: int = 200) -> Response:
    return Response(data="", status_code=status_code)


@app.get("/")
async def index(request):
    return _empty()


@app.get("/user/<id>")
async def get_user(request, id: str):
    result = validate_user_id(id)
    if result is None:
        return _empty(400)
    return _json(result)


@app.post("/user")
async def create_user(request):
    return _empty()


@app.get("/serialization")
async def serialization(request):
    # Parse raw query string to detect duplicate/extra parameters.
    raw_qs = request.scope.get("query_string", b"").decode("latin-1") if hasattr(request, "scope") else ""
    if not raw_qs:
        # Fallback: use query_params
        qp = request.query_params
        if len(qp) != 1 or "seed" not in qp:
            return _empty(400)
        seed = qp["seed"]
    else:
        pairs = parse_qsl(raw_qs, keep_blank_values=True)
        if len(pairs) != 1 or pairs[0][0] != "seed":
            return _empty(400)
        seed = pairs[0][1]
    if not re.fullmatch("[a-z]{8}", seed):
        return _empty(400)
    return _json([{"seed": seed} for _ in range(ITEM_COUNT)])


@app.post("/deserialization")
async def deserialization(request):
    mt = media_type(request.headers.get("content-type", ""))
    if not is_json_media_type(mt):
        return _empty(415)
    # Check for query params.
    if request.query_params:
        return _empty(400)
    body = await request.read_body()
    result = validate_deserialization(body)
    if result is None:
        return _empty(400)
    return _json(result)


@app.post("/upload")
async def upload(request):
    ct = request.headers.get("content-type", "")
    if not is_multipart_form_data(media_type(ct)):
        return _empty(415)
    boundary = validate_boundary(ct)
    if boundary is None:
        return _empty(400)
    body = await request.read_body()
    data = parse_multipart_file(body, boundary)
    if data is None:
        return _empty(400)
    return _json(compute_upload(data))
