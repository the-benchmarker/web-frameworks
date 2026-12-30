"""Serve the six v2 benchmark routes with Index.py."""
import logging

logging.disable(logging.CRITICAL)

from indexpy import Index, JSONResponse, HttpResponse, request

from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, media_type,
    parse_multipart_file, parse_serialization_query, validate_boundary,
    validate_deserialization, validate_user_id,
)

app = Index()


@app.router.http.get("/")
async def homepage():
    return HttpResponse(200)


@app.router.http.get("/user/{user_id}")
async def user_info():
    result = validate_user_id(request.path_params["user_id"])
    if result is None:
        return HttpResponse(400)
    return JSONResponse(result)


@app.router.http.post("/user")
async def create_user():
    return HttpResponse(200)


@app.router.http.get("/serialization")
async def serialization():
    result = parse_serialization_query(request.query_params)
    if result is None:
        return HttpResponse(400)
    return JSONResponse(result)


@app.router.http.post("/deserialization")
async def deserialization():
    mt = media_type(request.headers.get("content-type", ""))
    if not is_json_media_type(mt):
        return HttpResponse(415)
    if request.query_params:
        return HttpResponse(400)
    result = validate_deserialization(await request.body)
    if result is None:
        return HttpResponse(400)
    return JSONResponse(result)


@app.router.http.post("/upload")
async def upload():
    ct = request.headers.get("content-type", "")
    if not is_multipart_form_data(media_type(ct)):
        return HttpResponse(415)
    boundary = validate_boundary(ct)
    if boundary is None:
        return HttpResponse(400)
    data = parse_multipart_file(await request.body, boundary)
    if data is None:
        return HttpResponse(400)
    return JSONResponse(compute_upload(data))
