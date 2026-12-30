"""Serve the six v2 benchmark routes with Oxapy."""
import logging, sys
from urllib.parse import unquote

logging.disable(logging.CRITICAL)

from oxapy import Oxapy, Router, Response, Status, get, post
from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_serialization_query, validate_boundary,
    validate_deserialization, validate_user_id,
)


@get("/")
def index(request):
    return Response("", Status.OK, "text/plain")


@get("/user/{id}")
def get_user(request, id: str):
    # Oxapy does not percent-decode path parameters; decode here.
    result = validate_user_id(unquote(id))
    if result is None:
        return Response("", Status.BAD_REQUEST, "text/plain")
    return Response(json_dumps(result).decode(), Status.OK, "application/json")


@post("/user")
def create_user(request):
    return Response("", Status.OK, "text/plain")


@get("/serialization")
def serialization(request):
    result = parse_serialization_query(request.query)
    if result is None:
        return Response("", Status.BAD_REQUEST, "text/plain")
    return Response(json_dumps(result).decode(), Status.OK, "application/json")


@post("/deserialization")
def deserialization(request):
    ct = request.headers.get("content-type", "")
    if not is_json_media_type(media_type(ct)):
        return Response("", Status.UNSUPPORTED_MEDIA_TYPE, "text/plain")
    if request.query:
        return Response("", Status.BAD_REQUEST, "text/plain")
    body = request.data
    if body is None:
        # Oxapy does not read the body for content types it does not
        # recognize (e.g. application/problem+json). The raw bytes are
        # not accessible from Python; reject as bad request.
        return Response("", Status.BAD_REQUEST, "text/plain")
    if isinstance(body, str):
        body = body.encode("utf-8", errors="surrogateescape")
    result = validate_deserialization(body)
    if result is None:
        return Response("", Status.BAD_REQUEST, "text/plain")
    return Response(json_dumps(result).decode(), Status.OK, "application/json")


@post("/upload")
def upload(request):
    ct = request.headers.get("content-type", "")
    if not is_multipart_form_data(media_type(ct)):
        return Response("", Status.UNSUPPORTED_MEDIA_TYPE, "text/plain")
    boundary = validate_boundary(ct)
    if boundary is None:
        return Response("", Status.BAD_REQUEST, "text/plain")
    files = request.files
    if not files or "file" not in files:
        return Response("", Status.BAD_REQUEST, "text/plain")
    f = files["file"]
    # Empty filename means unselected file input.
    if not f.name:
        return Response("", Status.BAD_REQUEST, "text/plain")
    return Response(json_dumps(compute_upload(f.content)).decode(), Status.OK, "application/json")


def main():
    (
        Oxapy(("0.0.0.0", 3000))
        .attach(
            Router()
            .route(index)
            .route(get_user)
            .route(create_user)
            .route(serialization)
            .route(deserialization)
            .route(upload)
        )
        .run()
    )


if __name__ == "__main__":
    main()
