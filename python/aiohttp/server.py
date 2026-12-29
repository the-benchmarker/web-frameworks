"""Serve the six v2 benchmark routes with aiohttp."""
import logging

logging.disable(logging.CRITICAL)

from aiohttp import web

from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_serialization_query, validate_boundary,
    validate_deserialization, validate_user_id,
)

def _json(data: object, status: int = 200) -> web.Response:
    return web.Response(body=json_dumps(data), status=status, content_type="application/json")

async def index(request: web.Request) -> web.Response:
    return web.Response()

async def user_info(request: web.Request) -> web.Response:
    result = validate_user_id(request.match_info["id"])
    if result is None:
        return web.Response(status=400)
    return _json(result)

async def user(request: web.Request) -> web.Response:
    return web.Response()

async def serialization(request: web.Request) -> web.Response:
    result = parse_serialization_query(request.query)
    if result is None:
        return web.Response(status=400)
    return _json(result)

async def deserialization(request: web.Request) -> web.Response:
    mt = media_type(request.headers.get("Content-Type"))
    if not is_json_media_type(mt):
        return web.Response(status=415)
    if request.query:
        return web.Response(status=400)
    result = validate_deserialization(await request.read())
    if result is None:
        return web.Response(status=400)
    return _json(result)

async def upload(request: web.Request) -> web.Response:
    ct = request.headers.get("Content-Type", "")
    if not is_multipart_form_data(media_type(ct)):
        return web.Response(status=415)
    if validate_boundary(ct) is None:
        return web.Response(status=400)
    try:
        reader = await request.multipart()
        file_data = None
        file_count = 0
        async for part in reader:
            if part.name == "file" and part.filename:
                file_count += 1
                if file_count == 1:
                    file_data = await part.read()
    except ValueError:
        # Malformed multipart framing (missing boundary, truncated part,
        # undecodable headers): aiohttp raises ValueError while parsing.
        return web.Response(status=400)
    if file_count != 1 or file_data is None:
        return web.Response(status=400)
    return _json(compute_upload(file_data))

app = web.Application()
app.router.add_get("/", index)
app.router.add_get("/user/{id}", user_info)
app.router.add_post("/user", user)
app.router.add_get("/serialization", serialization)
app.router.add_post("/deserialization", deserialization)
app.router.add_post("/upload", upload)

if __name__ == "__main__":
    web.run_app(app, host="0.0.0.0", port=3000, access_log=None, print=None)
