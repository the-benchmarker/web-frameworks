"""Serve the six v2 benchmark routes with Index.py."""
import logging

logging.disable(logging.CRITICAL)

from indexpy import Index, JSONResponse, HttpResponse, request

from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data,
    media_type, parse_serialization_query, validate_boundary,
    validate_deserialization, validate_user_id,
)

app = Index()


@app.router.get("/")
async def homepage():
    return HttpResponse(200)


@app.router.get("/user/{user_id}")
async def user():
    result = validate_user_id(request.path_params["user_id"])
    if result is None:
        return HttpResponse(400)
    return JSONResponse(result)


@app.router.post("/user")
async def userinfo():
    return HttpResponse(200)


@app.router.get("/serialization")
async def serialization():
    result = parse_serialization_query(request.query_params)
    if result is None:
        return HttpResponse(400)
    return JSONResponse(result)


@app.router.post("/deserialization")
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


@app.router.post("/upload")
async def upload():
    ct = request.headers.get("content-type", "")
    if not is_multipart_form_data(media_type(ct)):
        return HttpResponse(415)
    if validate_boundary(ct) is None:
        return HttpResponse(400)
    form = await request.form
    files = form.getlist("file") if form else []
    # A text field named "file" cannot supply the file.
    if any(isinstance(f, str) for f in files):
        return HttpResponse(400)
    # Filter out unselected file inputs (empty filename).
    selected = [f for f in files if getattr(f, "filename", None)]
    if len(selected) != 1:
        return HttpResponse(400)
    return JSONResponse(compute_upload(await selected[0].aread()))
