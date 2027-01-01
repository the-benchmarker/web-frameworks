"""Serve the six v2 benchmark routes with Oxapy."""
import logging, sys

logging.disable(logging.CRITICAL)

import oxapy
from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_serialization_query, validate_boundary,
    validate_deserialization, validate_user_id,
)

app = oxapy.Oxapy()

@app.get("/")
async def index(ctx):
    return ""

@app.get("/user/{id}")
async def get_user(ctx, id: str):
    result = validate_user_id(id)
    if result is None:
        ctx.response.status = 400
        return ""
    ctx.response.content_type = "application/json"
    return json_dumps(result).decode()

@app.post("/user")
async def create_user(ctx):
    return ""
