"""Serve the six v2 benchmark routes with Falcon."""
import logging

logging.disable(logging.CRITICAL)

import falcon

from v2 import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_serialization_query, validate_boundary,
    validate_deserialization, validate_user_id,
)

def _json(resp: falcon.Response, data: object, status: int = 200) -> None:
    resp.status = status
    resp.content_type = "application/json"
    resp.data = json_dumps(data)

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
        result = validate_deserialization(req.bounded_stream.read())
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
        # Read raw body and extract the file part manually.
        # Falcon's get_media() requires a multipart handler plugin.
        body = req.bounded_stream.read()
        delimiter = b"--" + boundary
        file_data = None
        file_count = 0
        for part in body.split(delimiter):
            if b'name="file"' in part and b'filename="' in part:
                fn_start = part.find(b'filename="') + 10
                fn_end = part.find(b'"', fn_start)
                if fn_end > fn_start:  # non-empty filename
                    file_count += 1
                    if file_count == 1:
                        header_end = part.find(b"\r\n\r\n")
                        if header_end >= 0:
                            data = part[header_end + 4:]
                            if data.endswith(b"\r\n"):
                                data = data[:-2]
                            file_data = data
        if file_count != 1 or file_data is None:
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
