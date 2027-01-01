"""Serve the six v2 benchmark routes with FastAPI (peregrine server)."""
import logging

logging.disable(logging.CRITICAL)

from fastapi import FastAPI, Request, Response
from fastapi.responses import JSONResponse

from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data,
    media_type, parse_serialization_query, validate_boundary,
    validate_deserialization, validate_user_id,
)

app = FastAPI(openapi_url=None, docs_url=None, redoc_url=None)

@app.get("/")
async def index() -> Response:
    return Response()

@app.get("/user/{user_id}")
async def user_info(user_id: str) -> Response:
    result = validate_user_id(user_id)
    if result is None:
        return Response(status_code=400)
    return JSONResponse(result)

@app.post("/user")
async def user() -> Response:
    return Response()

@app.get("/serialization")
async def serialization(request: Request) -> Response:
    result = parse_serialization_query(request.query_params)
    if result is None:
        return Response(status_code=400)
    return JSONResponse(result)

@app.post("/deserialization")
async def deserialization(request: Request) -> Response:
    mt = media_type(request.headers.get("content-type"))
    if not is_json_media_type(mt):
        return Response(status_code=415)
    if request.query_params:
        return Response(status_code=400)
    result = validate_deserialization(await request.body())
    if result is None:
        return Response(status_code=400)
    return JSONResponse(result)

@app.post("/upload")
async def upload(request: Request) -> Response:
    ct = request.headers.get("content-type", "")
    if not is_multipart_form_data(media_type(ct)):
        return Response(status_code=415)
    if validate_boundary(ct) is None:
        return Response(status_code=400)
    form = await request.form()
    if isinstance(form.get("file"), str):
        return Response(status_code=400)
    files = [f for f in form.getlist("file") if not isinstance(f, str) and f.filename]
    if len(files) != 1:
        return Response(status_code=400)
    return JSONResponse(compute_upload(await files[0].read()))
