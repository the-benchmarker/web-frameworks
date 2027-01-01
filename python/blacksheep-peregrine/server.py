"""Serve the six v2 benchmark routes with BlackSheep (peregrine server)."""
import logging
import urllib.parse

logging.disable(logging.CRITICAL)

from blacksheep import Application, Request, Response
from blacksheep.server.responses import json as json_response

from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_multipart_file, serialization_response, validate_boundary,
    validate_deserialization, validate_seed, validate_user_id,
)

app = Application()


def _get_header(request: Request, name: bytes) -> str:
    """Get a header value from BlackSheep's header list."""
    for key, value in request.headers:
        if key.lower() == name.lower():
            return value.decode() if isinstance(value, bytes) else value
    return ""


def _raw_query_items(request: Request) -> list[tuple[str, str]]:
    """Parse the raw query string, preserving blank values and exact keys."""
    raw = request.url.query
    if not raw:
        return []
    if isinstance(raw, bytes):
        raw = raw.decode("utf-8", errors="replace")
    return urllib.parse.parse_qsl(raw, keep_blank_values=True)


@app.router.get("/")
async def index(request: Request) -> Response:
    return Response(200)


@app.router.get("/user/{user_id}")
async def user_info(request: Request, user_id: str) -> Response:
    result = validate_user_id(user_id)
    if result is None:
        return Response(400)
    return json_response(result)


@app.router.post("/user")
async def user(request: Request) -> Response:
    return Response(200)


@app.router.get("/serialization")
async def serialization(request: Request) -> Response:
    items = _raw_query_items(request)
    if len(items) != 1:
        return Response(400)
    key, value = items[0]
    if key != "seed":
        return Response(400)
    seed = validate_seed(value)
    if seed is None:
        return Response(400)
    return json_response(serialization_response(seed, 1))


@app.router.post("/deserialization")
async def deserialization(request: Request) -> Response:
    ct = _get_header(request, b"content-type")
    mt = media_type(ct)
    if not is_json_media_type(mt):
        return Response(415)
    if _raw_query_items(request):
        return Response(400)
    body = await request.read()
    result = validate_deserialization(body)
    if result is None:
        return Response(400)
    return json_response(result)


@app.router.post("/upload")
async def upload(request: Request) -> Response:
    ct = _get_header(request, b"content-type")
    if not is_multipart_form_data(media_type(ct)):
        return Response(415)
    boundary = validate_boundary(ct)
    if boundary is None:
        return Response(400)
    body = await request.read()
    file_data = parse_multipart_file(body, boundary)
    if file_data is None:
        return Response(400)
    return json_response(compute_upload(file_data))
