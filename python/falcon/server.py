"""Serve the six v2 benchmark routes with Falcon."""
import logging

logging.disable(logging.CRITICAL)

import falcon

from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_multipart_file, parse_serialization_query, validate_boundary,
    validate_deserialization, validate_user_id,
)

def _json(resp: falcon.Response, data: object, status: int = 200) -> None:
    resp.status = status
    resp.content_type = "application/json"
    resp.data = json_dumps(data)

def _read_body(req) -> bytes:
    """Read the full request body, including chunked bodies.

    bounded_stream is capped at Content-Length, which is absent for chunked
    requests, so it would read nothing for them. WSGI servers that decode
    chunked bodies say so via wsgi.input_terminated.
    """
    env = getattr(req, "env", None)
    if env is not None and "wsgi.input" in env:
        stream = env["wsgi.input"]
        if env.get("wsgi.input_terminated"):
            return stream.read()
        length = env.get("CONTENT_LENGTH", "")
        return stream.read(int(length)) if length.isdecimal() else b""
    return req.bounded_stream.read()

class IndexResource:
    def on_get(self, req, resp) -> None:
        resp.status = falcon.HTTP_200
        resp.data = b""

class UserResource:
    def on_post(self, req, resp) -> None:
        resp.status = falcon.HTTP_200
        resp.data = b""

class UserInfoResource:
    def on_get(self, req, resp, user_id: str) -> None:
        result = validate_user_id(user_id)
        if result is None:
            resp.status = falcon.HTTP_400
            return
        _json(resp, result)

class SerializationResource:
    def on_get(self, req, resp) -> None:
        result = parse_serialization_query(req.params)
        if result is None:
            resp.status = falcon.HTTP_400
            return
        _json(resp, result)

class DeserializationResource:
    def on_post(self, req, resp) -> None:
        mt = media_type(req.get_header("Content-Type"))
        if not is_json_media_type(mt):
            resp.status = falcon.HTTP_415
            return
        if req.params:
            resp.status = falcon.HTTP_400
            return
        result = validate_deserialization(_read_body(req))
        if result is None:
            resp.status = falcon.HTTP_400
            return
        _json(resp, result)

class UploadResource:
    def on_post(self, req, resp) -> None:
        ct = req.get_header("Content-Type") or ""
        if not is_multipart_form_data(media_type(ct)):
            resp.status = falcon.HTTP_415
            return
        boundary = validate_boundary(ct)
        if boundary is None:
            resp.status = falcon.HTTP_400
            return
        # Read raw body and extract the file part using the shared parser.
        body = _read_body(req)
        file_data = parse_multipart_file(body, boundary)
        if file_data is None:
            resp.status = falcon.HTTP_400
            return
        _json(resp, compute_upload(file_data))

app = falcon.App()
app.add_route("/", IndexResource())
app.add_route("/user", UserResource())
app.add_route("/user/{user_id}", UserInfoResource())
app.add_route("/serialization", SerializationResource())
app.add_route("/deserialization", DeserializationResource())
app.add_route("/upload", UploadResource())
