"""Serve the six v2 benchmark routes with BlackSheep."""
import logging

logging.disable(logging.CRITICAL)

from blacksheep import Application, Request, Response
from blacksheep.server.responses import json as json_response

from v2 import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, serialization_response, validate_boundary,
    validate_deserialization, validate_user_id,
)

app = Application()


def _get_header(request: Request, name: bytes) -> str:
    """Get a header value from BlackSheep's header list."""
    for key, value in request.headers:
        if key.lower() == name.lower():
            return value.decode() if isinstance(value, bytes) else value
    return ""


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
    # BlackSheep query is a dict of str -> list[str]
    query = request.query
    seed_values = query.get(b"seed", query.get("seed", []))
    if isinstance(seed_values, bytes):
        seed_values = [seed_values]
    seed = seed_values[0] if seed_values else None
    if isinstance(seed, bytes):
        seed = seed.decode()
    count = sum(len(v) if isinstance(v, list) else 1 for v in query.values())
    result = serialization_response(seed, count)
    if result is None:
        return Response(400)
    return json_response(result)


@app.router.post("/deserialization")
async def deserialization(request: Request) -> Response:
    ct = _get_header(request, b"content-type")
    mt = media_type(ct)
    if not is_json_media_type(mt):
        return Response(415)
    if request.query:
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
    delimiter = b"--" + boundary
    file_data = None
    file_count = 0
    for part in body.split(delimiter):
        if b'name="file"' in part and b'filename="' in part:
            fn_start = part.find(b'filename="') + 10
            fn_end = part.find(b'"', fn_start)
            if fn_end > fn_start:
                file_count += 1
                if file_count == 1:
                    header_end = part.find(b"\r\n\r\n")
                    if header_end >= 0:
                        data = part[header_end + 4:]
                        if data.endswith(b"\r\n"):
                            data = data[:-2]
                        file_data = data
    if file_count != 1 or file_data is None:
        return Response(400)
    return json_response(compute_upload(file_data))
