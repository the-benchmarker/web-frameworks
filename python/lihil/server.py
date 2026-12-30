"""Serve the six v2 benchmark routes with Lihil."""
import logging, sys

logging.disable(logging.CRITICAL)

from lihil import Lihil, Route, Request
from lihil.vendors import Response
from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_multipart_file, parse_serialization_query, validate_boundary,
    validate_deserialization, validate_user_id,
)

root = Route()
user_route = root / "user"


@root.get
async def homepage() -> Response:
    return Response(content=b"", media_type="text/plain")


@user_route.sub("/{user_id}").get
async def get_user(user_id: str) -> Response:
    result = validate_user_id(user_id)
    if result is None:
        return Response(content=b"", status_code=400)
    return Response(content=json_dumps(result), media_type="application/json")


@user_route.post
async def create_user() -> Response:
    return Response(content=b"", media_type="text/plain")


@root.sub("/serialization").get
async def serialization(request: Request) -> Response:
    result = parse_serialization_query(request.query_params)
    if result is None:
        return Response(content=b"", status_code=400)
    return Response(content=json_dumps(result), media_type="application/json")


@root.sub("/deserialization").post
async def deserialization(request: Request) -> Response:
    ct = request.headers.get("content-type", "")
    if not is_json_media_type(media_type(ct)):
        return Response(content=b"", status_code=415)
    if request.query_params:
        return Response(content=b"", status_code=400)
    body = await request.body()
    result = validate_deserialization(body)
    if result is None:
        return Response(content=b"", status_code=400)
    return Response(content=json_dumps(result), media_type="application/json")


@root.sub("/upload").post
async def upload(request: Request) -> Response:
    ct = request.headers.get("content-type", "")
    if not is_multipart_form_data(media_type(ct)):
        return Response(content=b"", status_code=415)
    boundary = validate_boundary(ct)
    if boundary is None:
        return Response(content=b"", status_code=400)
    body = await request.body()
    data = parse_multipart_file(body, boundary)
    if data is None:
        return Response(content=b"", status_code=400)
    return Response(content=json_dumps(compute_upload(data)), media_type="application/json")


app = Lihil(root)
