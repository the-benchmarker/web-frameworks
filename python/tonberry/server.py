"""Serve the six v2 benchmark routes with Tonberry."""
import logging, sys

logging.disable(logging.CRITICAL)

from tonberry import Tonberry, Request, Response
from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_serialization_query, validate_boundary,
    validate_deserialization, validate_user_id,
)

app = Tonberry()

@app.route("/", methods=["GET"])
async def index(request: Request) -> Response:
    return Response(text="")

@app.route("/user/{id}", methods=["GET"])
async def get_user(request: Request, id: str) -> Response:
    result = validate_user_id(id)
    if result is None:
        return Response(status=400)
    return Response(text=json_dumps(result).decode(), content_type="application/json")

@app.route("/user", methods=["POST"])
async def create_user(request: Request) -> Response:
    return Response(text="")
