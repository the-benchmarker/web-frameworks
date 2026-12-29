"""Serve the six v2 benchmark routes with Baize (ASGI)."""
import logging, sys

logging.disable(logging.CRITICAL)

from baize.asgi import Baize, Request, Response
from v2 import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_serialization_query, validate_boundary,
    validate_deserialization, validate_user_id,
)

app = Baize()

@app.route("/", methods=["GET"])
async def index(request: Request) -> Response:
    return Response("")

@app.route("/user/{user_id}", methods=["GET"])
async def user_info(request: Request, user_id: str) -> Response:
    result = validate_user_id(user_id)
    if result is None:
        return Response("", status=400)
    return Response(json_dumps(result).decode(), content_type="application/json")

@app.route("/user", methods=["POST"])
async def user(request: Request) -> Response:
    return Response("")

@app.route("/serialization", methods=["GET"])
async def serialization(request: Request) -> Response:
    result = parse_serialization_query(request.query_params)
    if result is None:
        return Response("", status=400)
    return Response(json_dumps(result).decode(), content_type="application/json")

@app.route("/deserialization", methods=["POST"])
async def deserialization(request: Request) -> Response:
    mt = media_type(request.headers.get("content-type", ""))
    if not is_json_media_type(mt):
        return Response("", status=415)
    if request.query_params:
        return Response("", status=400)
    result = validate_deserialization(await request.body())
    if result is None:
        return Response("", status=400)
    return Response(json_dumps(result).decode(), content_type="application/json")

@app.route("/upload", methods=["POST"])
async def upload(request: Request) -> Response:
    ct = request.headers.get("content-type", "")
    if not is_multipart_form_data(media_type(ct)):
        return Response("", status=415)
    if validate_boundary(ct) is None:
        return Response("", status=400)
    form = await request.form()
    files = form.getlist("file") if form else []
    selected = [f for f in files if hasattr(f, "filename") and f.filename]
    if len(selected) != 1:
        return Response("", status=400)
    data = await selected[0].read()
    return Response(json_dumps(compute_upload(data)).decode(), content_type="application/json")
