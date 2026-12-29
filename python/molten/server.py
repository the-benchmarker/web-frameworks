"""Serve the six v2 benchmark routes with Molten."""
import logging, sys

logging.disable(logging.CRITICAL)

from molten import App, Route, Request, Response
from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_serialization_query, validate_boundary,
    validate_deserialization, validate_user_id,
)

async def index(request: Request) -> Response:
    return Response(status=200, content=b"")

async def get_user(request: Request) -> Response:
    result = validate_user_id(request.params.path.get("id", ""))
    if result is None:
        return Response(status=400)
    return Response(status=200, content=json_dumps(result), headers={"Content-Type": "application/json"})

async def create_user(request: Request) -> Response:
    return Response(status=200, content=b"")

async def serialization(request: Request) -> Response:
    result = parse_serialization_query(request.params.query)
    if result is None:
        return Response(status=400)
    return Response(status=200, content=json_dumps(result), headers={"Content-Type": "application/json"})

async def deserialization(request: Request) -> Response:
    mt = media_type(request.headers.get("Content-Type", ""))
    if not is_json_media_type(mt):
        return Response(status=415)
    if request.params.query:
        return Response(status=400)
    body = await request.body.read()
    result = validate_deserialization(body)
    if result is None:
        return Response(status=400)
    return Response(status=200, content=json_dumps(result), headers={"Content-Type": "application/json"})

async def upload(request: Request) -> Response:
    ct = request.headers.get("Content-Type", "")
    if not is_multipart_form_data(media_type(ct)):
        return Response(status=415)
    if validate_boundary(ct) is None:
        return Response(status=400)
    return Response(status=400)

routes = [
    Route("/", index, methods=["GET"]),
    Route("/user/{id}", get_user, methods=["GET"]),
    Route("/user", create_user, methods=["POST"]),
    Route("/serialization", serialization, methods=["GET"]),
    Route("/deserialization", deserialization, methods=["POST"]),
    Route("/upload", upload, methods=["POST"]),
]

app = App(routes=routes)
