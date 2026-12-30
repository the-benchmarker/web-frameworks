"""Serve the six v2 benchmark routes with Micropie."""
import logging
from urllib.parse import parse_qs

logging.disable(logging.CRITICAL)

from micropie import App

from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, media_type,
    parse_multipart_file, parse_serialization_query, validate_boundary,
    validate_deserialization, validate_user_id,
)


class BenchmarkApp(App):
    """v2 routes. Micropie dispatches to the method named after the first
    path segment; the current request is available as ``self.request``."""

    def index(self):
        # GET /
        return ""

    def user(self, user_id=None):
        # GET /user/{id} and POST /user share the "user" segment.
        if self.request.method == "POST":
            return ""
        if not isinstance(user_id, str):
            user_id = ""
        result = validate_user_id(user_id)
        if result is None:
            return 400, ""
        return result

    def serialization(self):
        # GET /serialization?seed=xxxxxxxx. Parse with keep_blank_values so
        # blank or extra parameters are visible (Micropie's own query parsing
        # drops blank values, which would hide e.g. "&other=").
        query = parse_qs(
            self.request.scope.get("query_string", b""), keep_blank_values=True
        )
        result = parse_serialization_query(query)
        if result is None:
            return 400, ""
        return result

    def deserialization(self):
        # POST /deserialization
        scope = self.request.scope
        content_type = scope.get("original_content_type", "")
        if not is_json_media_type(media_type(content_type)):
            return 415, ""
        if scope.get("query_string"):
            return 400, ""
        result = validate_deserialization(scope.get("raw_body", b""))
        if result is None:
            return 400, ""
        return result

    def upload(self):
        # POST /upload
        scope = self.request.scope
        content_type = scope.get("original_content_type", "")
        if not is_multipart_form_data(media_type(content_type)):
            return 415, ""
        boundary = validate_boundary(content_type)
        if boundary is None:
            return 400, ""
        data = parse_multipart_file(scope.get("raw_body", b""), boundary)
        if data is None:
            return 400, ""
        return compute_upload(data)


micropie_app = BenchmarkApp()


async def app(scope, receive, send):
    """ASGI entry point (``server:app``).

    Micropie 0.32 parses request bodies itself before dispatching: it would
    return 400 for malformed JSON under any Content-Type containing the
    substring "application/json" (e.g. the unsupported "application/jsonp",
    which must be 415), and it requires the optional ``multipart`` package
    for multipart bodies (not installed here, so it would return 500).
    This wrapper therefore buffers the body, records the raw bytes and the
    original Content-Type in the scope, presents an inert Content-Type to
    Micropie, and replays the body so the handlers above can validate the
    raw request themselves.
    """
    if scope["type"] != "http":
        await micropie_app(scope, receive, send)
        return
    chunks = []
    while True:
        message = await receive()
        if message["type"] == "http.disconnect":
            return
        chunks.append(message.get("body", b""))
        if not message.get("more_body", False):
            break
    body = b"".join(chunks)
    scope["raw_body"] = body
    headers = []
    original_content_type = ""
    for name, value in scope.get("headers", []):
        if name.lower() == b"content-type":
            original_content_type = value.decode("latin-1")
            value = b"application/octet-stream"
        headers.append((name, value))
    scope["headers"] = headers
    scope["original_content_type"] = original_content_type
    delivered = False

    async def replay_receive():
        nonlocal delivered
        if not delivered:
            delivered = True
            return {"type": "http.request", "body": body, "more_body": False}
        return {"type": "http.request", "body": b"", "more_body": False}

    await micropie_app(scope, replay_receive, send)
