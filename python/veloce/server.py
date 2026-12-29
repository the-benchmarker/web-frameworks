"""Serve the six v2 benchmark routes with Veloce."""
import logging, sys

logging.disable(logging.CRITICAL)

from veloce import Veloce, Request, Response
from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_serialization_query, validate_boundary,
    validate_deserialization, validate_user_id,
)

app = Veloce()

@app.get("/")
async def index(req: Request) -> Response:
    return Response.text("")

@app.get("/user/{id}")
async def get_user(req: Request, id: str) -> Response:
    result = validate_user_id(id)
    if result is None:
        return Response.status(400)
    return Response.json(result)

@app.post("/user")
async def create_user(req: Request) -> Response:
    return Response.text("")
