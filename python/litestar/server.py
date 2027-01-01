"""Serve the six v2 benchmark routes with Litestar."""
import logging, sys
import urllib.parse

logging.disable(logging.CRITICAL)

from litestar import Litestar, MediaType, Request, get, post
from litestar.response import Response as LSResponse
from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_serialization_query, validate_boundary,
    validate_deserialization, validate_seed, validate_user_id,
)


def _raw_query_items(request: Request) -> list[tuple[str, str]]:
    """Parse the raw query string, preserving blank values and exact keys."""
    raw = request.scope.get("query_string", b"")
    if not raw:
        return []
    if isinstance(raw, bytes):
        raw = raw.decode("utf-8", errors="replace")
    return urllib.parse.parse_qsl(raw, keep_blank_values=True)

@get("/", media_type=MediaType.TEXT)
async def index() -> str:
    return ""

@get("/user/{user_id:str}", media_type=MediaType.JSON)
async def get_user(user_id: str) -> LSResponse:
    result = validate_user_id(user_id)
    if result is None:
        return LSResponse(content=None, status_code=400)
    return LSResponse(content=json_dumps(result).decode(), media_type=MediaType.JSON)

@post("/user", media_type=MediaType.TEXT, status_code=200)
async def create_user() -> str:
    return ""

@get("/serialization", media_type=MediaType.JSON)
async def serialization(request: Request) -> LSResponse:
    items = _raw_query_items(request)
    if len(items) != 1:
        return LSResponse(content=None, status_code=400)
    key, value = items[0]
    if key != "seed":
        return LSResponse(content=None, status_code=400)
    seed = validate_seed(value)
    if seed is None:
        return LSResponse(content=None, status_code=400)
    from benchmark import build_serialization
    return LSResponse(content=json_dumps(build_serialization(seed)).decode(), media_type=MediaType.JSON)


@post("/deserialization", media_type=MediaType.JSON, status_code=200)
async def deserialization(request: Request) -> LSResponse:
    mt = media_type(request.headers.get("Content-Type"))
    if not is_json_media_type(mt):
        return LSResponse(content=None, status_code=415)
    if _raw_query_items(request):
        return LSResponse(content=None, status_code=400)
    result = validate_deserialization(await request.body())
    if result is None:
        return LSResponse(content=None, status_code=400)
    return LSResponse(content=json_dumps(result).decode(), media_type=MediaType.JSON)

@post("/upload", media_type=MediaType.JSON, status_code=200)
async def upload(request: Request) -> LSResponse:
    ct = request.headers.get("Content-Type", "")
    if not is_multipart_form_data(media_type(ct)):
        return LSResponse(content=None, status_code=415)
    if validate_boundary(ct) is None:
        return LSResponse(content=None, status_code=400)
    form = await request.form()
    file = form.get("file")
    if not file or not getattr(file, "filename", None):
        return LSResponse(content=None, status_code=400)
    data = await file.read()
    return LSResponse(content=json_dumps(compute_upload(data)).decode(), media_type=MediaType.JSON)

app = Litestar(
    route_handlers=[index, get_user, create_user, serialization, deserialization, upload],
    openapi_config=None,
)
