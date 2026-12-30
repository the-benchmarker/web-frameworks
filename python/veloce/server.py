"""Serve the six v2 benchmark routes with Veloce."""
import logging, sys

logging.disable(logging.CRITICAL)

from veloce import Veloce, Request, Response
from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_multipart_file, parse_serialization_query, validate_boundary,
    validate_deserialization, validate_user_id,
)

app = Veloce()


@app.get("/")
async def index(req: Request) -> Response:
    return Response(status_code=200, body=b"", content_type="text/plain")


@app.get("/user/{id}")
async def get_user(req: Request, id: str) -> Response:
    result = validate_user_id(id)
    if result is None:
        return Response(status_code=400, body=b"", content_type="text/plain")
    return Response(status_code=200, body=json_dumps(result), content_type="application/json")


@app.post("/user")
async def create_user(req: Request) -> Response:
    return Response(status_code=200, body=b"", content_type="text/plain")


@app.get("/serialization")
async def serialization(req: Request) -> Response:
    result = parse_serialization_query(req.args)
    if result is None:
        return Response(status_code=400, body=b"", content_type="text/plain")
    return Response(status_code=200, body=json_dumps(result), content_type="application/json")


@app.post("/deserialization")
async def deserialization(req: Request) -> Response:
    ct = req.headers.get("content-type", "")
    if not is_json_media_type(media_type(ct)):
        return Response(status_code=415, body=b"", content_type="text/plain")
    if req.args:
        return Response(status_code=400, body=b"", content_type="text/plain")
    body = await req.body()
    result = validate_deserialization(body)
    if result is None:
        return Response(status_code=400, body=b"", content_type="text/plain")
    return Response(status_code=200, body=json_dumps(result), content_type="application/json")


@app.post("/upload")
async def upload(req: Request) -> Response:
    ct = req.headers.get("content-type", "")
    if not is_multipart_form_data(media_type(ct)):
        return Response(status_code=415, body=b"", content_type="text/plain")
    boundary = validate_boundary(ct)
    if boundary is None:
        return Response(status_code=400, body=b"", content_type="text/plain")
    body = await req.body()
    data = parse_multipart_file(body, boundary)
    if data is None:
        return Response(status_code=400, body=b"", content_type="text/plain")
    return Response(status_code=200, body=json_dumps(compute_upload(data)), content_type="application/json")
