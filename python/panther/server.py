"""Serve the six v2 benchmark routes with Panther."""
import logging, sys

logging.disable(logging.CRITICAL)

from panther import Panther
from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_serialization_query, validate_boundary,
    validate_deserialization, validate_user_id,
)

app = Panther(__name__)

@app.get("/")
async def index(request):
    return ""

@app.get("/user/<id>")
async def get_user(request, id: str):
    result = validate_user_id(id)
    if result is None:
        return "", 400
    return json_dumps(result).decode(), 200, {"Content-Type": "application/json"}

@app.post("/user")
async def create_user(request):
    return ""
