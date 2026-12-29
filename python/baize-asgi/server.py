"""Serve the six v2 benchmark routes with Baize (ASGI)."""
import logging

logging.disable(logging.CRITICAL)

from baize.asgi import JSONResponse, Request, Response, Router, request_response

from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data,
    media_type, parse_serialization_query, validate_boundary,
    validate_deserialization, validate_user_id,
)


async def index(request: Request) -> Response:
    if request.method != "GET":
        return Response(404)
    return Response(200)


async def user_info(request: Request) -> Response:
    if request.method != "GET":
        return Response(404)
    result = validate_user_id(request.path_params["user_id"])
    if result is None:
        return Response(400)
    return JSONResponse(result)


async def user(request: Request) -> Response:
    if request.method != "POST":
        return Response(404)
    return Response(200)


async def serialization(request: Request) -> Response:
    if request.method != "GET":
        return Response(404)
    result = parse_serialization_query(request.query_params)
    if result is None:
        return Response(400)
    return JSONResponse(result)


async def deserialization(request: Request) -> Response:
    if request.method != "POST":
        return Response(404)
    mt = media_type(request.headers.get("content-type", ""))
    if not is_json_media_type(mt):
        return Response(415)
    if request.query_params:
        return Response(400)
    result = validate_deserialization(await request.body)
    if result is None:
        return Response(400)
    return JSONResponse(result)


async def upload(request: Request) -> Response:
    if request.method != "POST":
        return Response(404)
    ct = request.headers.get("content-type", "")
    if not is_multipart_form_data(media_type(ct)):
        return Response(415)
    if validate_boundary(ct) is None:
        return Response(400)
    form = await request.form
    files = form.getlist("file")
    # A text field named "file" cannot supply the file.
    if any(isinstance(f, str) for f in files):
        return Response(400)
    # Filter out unselected file inputs (empty filename).
    selected = [f for f in files if f.filename]
    if len(selected) != 1:
        return Response(400)
    return JSONResponse(compute_upload(await selected[0].aread()))


app = Router(
    ("/", request_response(index)),
    ("/user/{user_id}", request_response(user_info)),
    ("/user", request_response(user)),
    ("/serialization", request_response(serialization)),
    ("/deserialization", request_response(deserialization)),
    ("/upload", request_response(upload)),
)
