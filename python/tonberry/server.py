"""Serve the six v2 benchmark routes with Tonberry."""
import logging
import re
from urllib.parse import parse_qsl

logging.disable(logging.CRITICAL)

from tonberry import create_app, expose, request, response
from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_multipart_file, validate_boundary,
    validate_deserialization, validate_user_id,
)

ITEM_COUNT = 100


class Root:
    @expose.get("/")
    async def index(self):
        resp = response.get()
        resp.body = b""
        resp.status = 200

    @expose.get("/user/{id}")
    async def get_user(self, id: str):
        resp = response.get()
        result = validate_user_id(id)
        if result is None:
            resp.body = b""
            resp.status = 400
            return
        resp.body = json_dumps(result)
        resp.status = 200
        resp.content_type = "application/json"

    @expose.post("/user")
    async def create_user(self):
        resp = response.get()
        resp.body = b""
        resp.status = 200

    @expose.get("/serialization")
    async def serialization(self):
        resp = response.get()
        req = request.get()
        raw_qs = req.raw_query_string or ""
        pairs = parse_qsl(raw_qs, keep_blank_values=True)
        if len(pairs) != 1 or pairs[0][0] != "seed":
            resp.body = b""
            resp.status = 400
            return
        seed = pairs[0][1]
        if not re.fullmatch("[a-z]{8}", seed):
            resp.body = b""
            resp.status = 400
            return
        resp.body = json_dumps([{"seed": seed} for _ in range(ITEM_COUNT)])
        resp.status = 200
        resp.content_type = "application/json"

    @expose.post("/deserialization")
    async def deserialization(self):
        resp = response.get()
        req = request.get()
        mt = media_type(req.params.get("content-type", "") if hasattr(req, "params") else "")
        # Access headers through the request object
        ct = ""
        try:
            ct = req.headers.get("content-type", "") if hasattr(req, "headers") else ""
        except Exception:
            pass
        mt = media_type(ct)
        if not is_json_media_type(mt):
            resp.body = b""
            resp.status = 415
            return
        if req.raw_query_string:
            resp.body = b""
            resp.status = 400
            return
        body = req.body if isinstance(req.body, bytes) else (req.body.encode() if isinstance(req.body, str) else b"")
        result = validate_deserialization(body)
        if result is None:
            resp.body = b""
            resp.status = 400
            return
        resp.body = json_dumps(result)
        resp.status = 200
        resp.content_type = "application/json"

    @expose.post("/upload")
    async def upload(self):
        resp = response.get()
        req = request.get()
        ct = ""
        try:
            ct = req.headers.get("content-type", "") if hasattr(req, "headers") else ""
        except Exception:
            pass
        if not is_multipart_form_data(media_type(ct)):
            resp.body = b""
            resp.status = 415
            return
        boundary = validate_boundary(ct)
        if boundary is None:
            resp.body = b""
            resp.status = 400
            return
        body = req.body if isinstance(req.body, bytes) else (req.body.encode() if isinstance(req.body, str) else b"")
        data = parse_multipart_file(body, boundary)
        if data is None:
            resp.body = b""
            resp.status = 400
            return
        resp.body = json_dumps(compute_upload(data))
        resp.status = 200
        resp.content_type = "application/json"


app = create_app()
app.routers[0].root = Root()
