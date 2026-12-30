"""Serve the six v2 benchmark routes with Molten."""
import logging, sys

logging.disable(logging.CRITICAL)

from molten import App, Route, Request, Response
from molten.http import HTTP_200, HTTP_400, HTTP_415
from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_multipart_file, parse_serialization_query, validate_boundary,
    validate_deserialization, validate_user_id,
)


def index(request: Request) -> Response:
    return Response(HTTP_200, content="")


def get_user(id: str, request: Request) -> Response:
    result = validate_user_id(id)
    if result is None:
        return Response(HTTP_400, content="")
    return Response(HTTP_200, content=json_dumps(result).decode(), headers={"Content-Type": "application/json"})


def create_user(request: Request) -> Response:
    return Response(HTTP_200, content="")


def serialization(request: Request) -> Response:
    result = parse_serialization_query(request.params)
    if result is None:
        return Response(HTTP_400, content="")
    return Response(HTTP_200, content=json_dumps(result).decode(), headers={"Content-Type": "application/json"})


def deserialization(request: Request) -> Response:
    mt = media_type(request.headers.get("Content-Type", ""))
    if not is_json_media_type(mt):
        return Response(HTTP_415, content="")
    if len(list(request.params)) > 0:
        return Response(HTTP_400, content="")
    body = request.body_file.read()
    result = validate_deserialization(body)
    if result is None:
        return Response(HTTP_400, content="")
    return Response(HTTP_200, content=json_dumps(result).decode(), headers={"Content-Type": "application/json"})


def upload(request: Request) -> Response:
    ct = request.headers.get("Content-Type", "")
    if not is_multipart_form_data(media_type(ct)):
        return Response(HTTP_415, content="")
    boundary = validate_boundary(ct)
    if boundary is None:
        return Response(HTTP_400, content="")
    body = request.body_file.read()
    data = parse_multipart_file(body, boundary)
    if data is None:
        return Response(HTTP_400, content="")
    return Response(HTTP_200, content=json_dumps(compute_upload(data)).decode(), headers={"Content-Type": "application/json"})


routes = [
    Route("/", index, method="GET"),
    Route("/user/{id}", get_user, method="GET"),
    Route("/user", create_user, method="POST"),
    Route("/serialization", serialization, method="GET"),
    Route("/deserialization", deserialization, method="POST"),
    Route("/upload", upload, method="POST"),
]

app = App(routes=routes)
