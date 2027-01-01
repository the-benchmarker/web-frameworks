"""Serve the six v2 benchmark routes with Molten."""
import logging
import re
from urllib.parse import parse_qsl

logging.disable(logging.CRITICAL)

from molten import (
    App, Route, Request, Response, QueryString,
    HTTP_200, HTTP_400, HTTP_415,
)
from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_multipart_file, validate_boundary,
    validate_deserialization, validate_user_id,
)

ITEM_COUNT = 100


def _json(data: object, status: str = HTTP_200) -> Response:
    return Response(
        status=status,
        content=json_dumps(data).decode(),
        headers={"Content-Type": "application/json"},
    )


def _empty(status: str = HTTP_200) -> Response:
    return Response(status=status, content="")


def index(request: Request) -> Response:
    return _empty()


def get_user(request: Request, id: str) -> Response:
    result = validate_user_id(id)
    if result is None:
        return _empty(HTTP_400)
    return _json(result)


def create_user(request: Request) -> Response:
    return _empty()


def serialization(request: Request, query_string: QueryString) -> Response:
    pairs = parse_qsl(query_string, keep_blank_values=True)
    if len(pairs) != 1 or pairs[0][0] != "seed":
        return _empty(HTTP_400)
    seed = pairs[0][1]
    if not re.fullmatch("[a-z]{8}", seed):
        return _empty(HTTP_400)
    return _json([{"seed": seed} for _ in range(ITEM_COUNT)])


def deserialization(request: Request, query_string: QueryString) -> Response:
    mt = media_type(request.headers.get("content-type", ""))
    if not is_json_media_type(mt):
        return _empty(HTTP_415)
    if query_string:
        return _empty(HTTP_400)
    body = request.body_file.read()
    result = validate_deserialization(body)
    if result is None:
        return _empty(HTTP_400)
    return _json(result)


def upload(request: Request) -> Response:
    ct = request.headers.get("content-type", "")
    if not is_multipart_form_data(media_type(ct)):
        return _empty(HTTP_415)
    boundary = validate_boundary(ct)
    if boundary is None:
        return _empty(HTTP_400)
    body = request.body_file.read()
    data = parse_multipart_file(body, boundary)
    if data is None:
        return _empty(HTTP_400)
    return _json(compute_upload(data))


routes = [
    Route("/", index, method="GET"),
    Route("/user/{id}", get_user, method="GET"),
    Route("/user", create_user, method="POST"),
    Route("/serialization", serialization, method="GET"),
    Route("/deserialization", deserialization, method="POST"),
    Route("/upload", upload, method="POST"),
]

app = App(routes=routes)
