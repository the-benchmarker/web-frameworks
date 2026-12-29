"""Serve the six v2 benchmark routes with Micropie.

Micropie 0.32 parses request bodies before the handler runs and only
recognizes "application/json" (substring match) as JSON — it misses
`+json` suffix types and the legacy aliases, and it requires the
optional `multipart` package for multipart bodies. The v2 contract
requires checking Content-Type before parsing and accepting all JSON
media types.

This implementation reads the raw body up front, sets
`scope["body_parsed"] = True` so micropie skips its own body parsing,
and validates using the shared benchmark helpers — while keeping
micropie's convention-based routing (method name = first path segment).
"""
import logging
import re

logging.disable(logging.CRITICAL)

from urllib.parse import parse_qsl

from micropie import App
from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_multipart_file, validate_boundary,
    validate_deserialization, validate_user_id,
)

ITEM_COUNT = 100


def _json_response(data: object, status: int = 200):
    return status, json_dumps(data).decode(), [("Content-Type", "application/json")]


class BenchmarkApp(App):
    async def __call__(self, scope, receive, send):
        if scope["type"] == "http" and scope.get("method") in ("POST", "PUT", "PATCH"):
            # Read the full body up front.
            body = b""
            while True:
                message = await receive()
                body += message.get("body", b"")
                if not message.get("more_body"):
                    break

            # Store raw body and skip micropie's body parsing.
            scope["_benchmark_raw_body"] = body
            scope["body_parsed"] = True

            # Provide a drained receive for micropie's internal use.
            sent = False

            async def drained_receive():
                nonlocal sent
                if not sent:
                    sent = True
                    return {"type": "http.request", "body": b"", "more_body": False}
                return {"type": "http.disconnect"}

            await super().__call__(scope, drained_receive, send)
        else:
            await super().__call__(scope, receive, send)

    def _raw_body(self) -> bytes:
        return self.request.scope.get("_benchmark_raw_body", b"")

    async def index(self):
        request = self.request
        if request.method == "GET" and not request.path_params:
            return ""
        return 404, ""

    async def user(self, *path_parts: str):
        request = self.request
        if request.method == "GET" and path_parts:
            result = validate_user_id(path_parts[0])
            if result is None:
                return 400, ""
            return _json_response(result)
        if request.method == "POST" and not path_parts:
            return ""
        return 404, ""

    async def serialization(self):
        request = self.request
        if request.method != "GET":
            return 404, ""
        query_string = request.scope.get("query_string", b"").decode("latin-1")
        pairs = parse_qsl(query_string, keep_blank_values=True)
        if len(pairs) != 1 or pairs[0][0] != "seed":
            return 400, ""
        seed = pairs[0][1]
        if not re.fullmatch("[a-z]{8}", seed):
            return 400, ""
        return _json_response([{"seed": seed} for _ in range(ITEM_COUNT)])

    async def deserialization(self):
        request = self.request
        if request.method != "POST":
            return 404, ""
        mt = media_type(request.headers.get("content-type", ""))
        if not is_json_media_type(mt):
            return 415, ""
        if request.scope.get("query_string"):
            return 400, ""
        result = validate_deserialization(self._raw_body())
        if result is None:
            return 400, ""
        return _json_response(result)

    async def upload(self):
        request = self.request
        if request.method != "POST":
            return 404, ""
        ct = request.headers.get("content-type", "")
        if not is_multipart_form_data(media_type(ct)):
            return 415, ""
        boundary = validate_boundary(ct)
        if boundary is None:
            return 400, ""
        data = parse_multipart_file(self._raw_body(), boundary)
        if data is None:
            return 400, ""
        return _json_response(compute_upload(data))


app = BenchmarkApp()
