"""Serve the six v2 benchmark routes with asgineer.

Asgineer API (v0.9):
  - request.method     -> HTTP method (str)
  - request.path       -> percent-decoded path (str)
  - request.querylist  -> list of (key, value) tuples from the query string
  - request.querydict  -> dict of query parameters
  - request.headers    -> dict with lowercase string keys/values
  - await request.get_body() -> raw body bytes
"""
import logging

logging.disable(logging.CRITICAL)

import asgineer
from v2 import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_multipart_file, serialization_response,
    validate_boundary, validate_deserialization, validate_user_id,
)


@asgineer.to_asgi
async def app(request):
    method = request.method
    path = request.path

    if method == "GET" and path == "/":
        return ""

    if method == "GET" and path.startswith("/user/"):
        user_id = path[6:]
        result = validate_user_id(user_id)
        if result is None:
            return 400, {}, ""
        return 200, {"Content-Type": "application/json"}, json_dumps(result).decode()

    if method == "POST" and path == "/user":
        return ""

    if method == "GET" and path == "/serialization":
        querylist = request.querylist
        seed = None
        if len(querylist) == 1 and querylist[0][0] == "seed":
            seed = querylist[0][1]
        result = serialization_response(seed, len(querylist))
        if result is None:
            return 400, {}, ""
        return 200, {"Content-Type": "application/json"}, json_dumps(result).decode()

    if method == "POST" and path == "/deserialization":
        ct = request.headers.get("content-type", "")
        if not is_json_media_type(media_type(ct)):
            return 415, {}, ""
        if request.querylist:
            return 400, {}, ""
        body = await request.get_body()
        result = validate_deserialization(body)
        if result is None:
            return 400, {}, ""
        return 200, {"Content-Type": "application/json"}, json_dumps(result).decode()

    if method == "POST" and path == "/upload":
        ct = request.headers.get("content-type", "")
        if not is_multipart_form_data(media_type(ct)):
            return 415, {}, ""
        boundary = validate_boundary(ct)
        if boundary is None:
            return 400, {}, ""
        body = await request.get_body()
        file_data = parse_multipart_file(body, boundary)
        if file_data is None:
            return 400, {}, ""
        return 200, {"Content-Type": "application/json"}, json_dumps(compute_upload(file_data)).decode()

    return 404, {}, ""
