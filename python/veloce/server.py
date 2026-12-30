"""Serve the six v2 benchmark routes with Veloce."""

import logging
from typing import Any

from benchmark import (
    ITEM_COUNT,
    MAX_ITEM_ID,
    build_serialization,
    compute_upload,
    is_json_media_type,
    is_multipart_form_data,
    media_type,
    validate_boundary,
    validate_deserialization,
    validate_seed,
    validate_user_id,
)
from veloce import HTTPException, PlainTextResponse, Request, UploadFile, Veloce

logging.disable(logging.CRITICAL)

app = Veloce()


@app.get("/")
async def index():
    return PlainTextResponse("")


@app.get("/user/{id}")
async def get_user(request: Request):
    result = validate_user_id(request.path_params["id"])
    if result is None:
        raise HTTPException(400)
    return result


@app.post("/user")
async def create_user():
    return PlainTextResponse("")


@app.get("/serialization")
async def serialization(request: Request):
    query = request.query_params
    seed = validate_seed(query.get("seed")) if len(query) == 1 else None
    if seed is None:
        raise HTTPException(400)
    return build_serialization(seed)


def sum_integer_ids(body: Any) -> int | None:
    """Add up the item IDs, or return None unless every one is a valid int."""
    try:
        items = body["items"]
        if type(items) is not list or len(items) != ITEM_COUNT:
            return None
        total = 0
        for item in items:
            value = item["id"]
            # An exact type check, because bool is a subclass of int.
            if type(value) is not int or not 0 <= value <= MAX_ITEM_ID:
                return None
            total += value
    except (KeyError, TypeError):
        return None
    return total


@app.post("/deserialization")
async def deserialization(request: Request):
    if not is_json_media_type(media_type(request.headers.get("content-type"))):
        raise HTTPException(415)
    if request.query_string:
        raise HTTPException(400)
    # `force` because the media type is checked above, legacy aliases included.
    checksum = sum_integer_ids(request.get_json(force=True))
    if checksum is not None:
        return {"count": ITEM_COUNT, "checksum": checksum}
    # An ID such as 2.0 is valid, but a float cannot tell it from 2.00000000000000001.
    result = validate_deserialization(await request.body())
    if result is None:
        raise HTTPException(400)
    return result


@app.post("/upload")
async def upload(request: Request):
    content_type = request.headers.get("content-type", "")
    if not is_multipart_form_data(media_type(content_type)):
        raise HTTPException(415)
    if validate_boundary(content_type) is None:
        raise HTTPException(400)
    file = (await request.form()).get("file")
    if not isinstance(file, UploadFile) or not file.filename:
        raise HTTPException(400)
    return compute_upload(await file.read())
