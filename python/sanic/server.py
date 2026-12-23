"""Serve the six v2 benchmark routes with Sanic."""

import json
import logging
import multiprocessing
import re
from collections.abc import Callable
from decimal import Decimal, InvalidOperation
from email import policy
from hashlib import sha256
from itertools import pairwise
from secrets import token_hex
from typing import Never
from urllib.parse import parse_qsl, unquote

from sanic import HTTPResponse, Request, Sanic
from sanic.headers import parse_content_header
from sanic.models.asgi import ASGIMessage, ASGIReceive, ASGIScope, ASGISend
from sanic.request import RequestParameters, parse_multipart_form
from sanic.response import empty, raw, text

# Disable access and error logs on native and ASGI workers.
logging.disable(logging.CRITICAL)
app = Sanic("benchmark")
app.config.ACCESS_LOG = False

ITEM_COUNT = 100
MAX_ITEM_ID = 1_000_000
JSON_NUMBER_TYPES = int | Decimal
JSON_TYPES = ("application/json", "text/x-json", "application/jsonrequest")
HTTP_TOKEN = r"[!#$%&'*+.^_`|~0-9A-Za-z-]+"
JSON_SUFFIX = re.compile(rf"{HTTP_TOKEN}/{HTTP_TOKEN}\+json")
BOUNDARY = re.compile(r"[0-9A-Za-z'()+_,./:=? -]{0,69}[0-9A-Za-z'()+_,./:=?-]")


async def asgi_app(
    scope: ASGIScope, receive: ASGIReceive, send: ASGISend
) -> None:
    """Pass Sanic response headers to Gunicorn as a concrete list."""

    async def send_response(message: ASGIMessage) -> None:
        if message["type"] == "http.response.start":
            message["headers"] = list(message.get("headers", ()))
        await send(message)

    await app(scope, receive, send_response)


def _json_response(data: object) -> HTTPResponse:
    body = json.dumps(data, separators=(",", ":")).encode()
    return raw(body, content_type="application/json")


def _media_type(request: Request) -> str:
    content_type = request.headers.get("content-type", "")
    return content_type.partition(";")[0].strip().lower()


def _reject_constant(value: str) -> Never:
    """Reject NaN and infinities, which are invalid in JSON."""
    raise ValueError(value)


@app.get("/")
async def index(request: Request) -> HTTPResponse:
    """Return an empty response for the static route."""
    return text("")


@app.get("/user/<user_id:str>")
async def user_info(request: Request, user_id: str) -> HTTPResponse:
    """Return the decoded eight-digit ID, preserving leading zeros."""
    user_id = unquote(user_id)
    if not re.fullmatch("[0-9]{8}", user_id):
        return empty(400)
    return _json_response({"id": user_id})


@app.post("/user")
async def user(request: Request) -> HTTPResponse:
    """Return an empty response for POST requests to /user."""
    return text("")


@app.get("/serialization")
async def serialization(request: Request) -> HTTPResponse:
    """Serialize 100 objects using the single eight-letter seed."""
    try:
        params = parse_qsl(
            request.query_string,
            keep_blank_values=True,
            strict_parsing=True,
            max_num_fields=1,
        )
    except ValueError:
        return empty(400)
    if len(params) != 1 or params[0][0] != "seed":
        return empty(400)
    seed = params[0][1]
    if not re.fullmatch("[a-z]{8}", seed):
        return empty(400)
    return _json_response([{"seed": seed} for _ in range(ITEM_COUNT)])


@app.post("/deserialization")
async def deserialization(request: Request) -> HTTPResponse:
    """Validate 100 items and return the count and sum of their IDs."""
    media = _media_type(request)
    if media not in JSON_TYPES and not JSON_SUFFIX.fullmatch(media):
        return empty(415)
    if request.query_string:
        return empty(400)
    try:
        data = json.loads(
            request.body,
            parse_float=Decimal,
            parse_constant=_reject_constant,
        )
    except ValueError, InvalidOperation, RecursionError:
        return empty(400)

    items = data.get("items") if isinstance(data, dict) else None
    if not isinstance(items, list) or len(items) != ITEM_COUNT:
        return empty(400)

    checksum = 0
    for item in items:
        value = item.get("id") if isinstance(item, dict) else None
        # Exclude JSON booleans because bool is a subclass of int.
        if isinstance(value, bool) or not isinstance(value, JSON_NUMBER_TYPES):
            return empty(400)
        if not 0 <= value <= MAX_ITEM_ID:
            return empty(400)
        item_id = int(value)
        if value != item_id:
            return empty(400)
        checksum += item_id
    return _json_response({"count": len(items), "checksum": checksum})


def _validate_part(body: bytes, start: int, end: int) -> None:
    """Raise ValueError for bad headers or a missing field name."""
    header_end = body.find(b"\r\n\r\n", start, end)
    if header_end < 0:
        raise ValueError("Incomplete part headers")
    disposition = None
    for line in body[start:header_end].decode().split("\r\n"):
        name, sep, value = line.partition(":")
        if (
            not sep
            or not re.fullmatch(HTTP_TOKEN, name)
            or "\n" in value
            or "\r" in value
        ):
            raise ValueError("Malformed part header")
        if name.lower() == "content-disposition":
            if disposition is not None:
                raise ValueError("Duplicate Content-Disposition")
            disposition, params = parse_content_header(value.strip())
            if disposition != "form-data" or "name" not in params:
                raise ValueError("Invalid Content-Disposition")
    if disposition is None:
        raise ValueError("Missing Content-Disposition")


# Sanic 25.12 documents the parser signature but omits annotations.
type _FormData = tuple[RequestParameters, RequestParameters]
_parse_form: Callable[[bytes, bytes], _FormData] = parse_multipart_form


def _multipart_form(request: Request) -> _FormData:
    """Validate multipart framing and parse the fields and files."""
    content_type = request.headers["content-type"]
    header = policy.default.header_factory("Content-Type", content_type)
    value = header.params.get("boundary", "")
    if header.defects or not BOUNDARY.fullmatch(value):
        raise ValueError("Invalid boundary")

    body = request.body
    boundary = value.encode("ascii")
    delimiter = re.compile(
        rb"--" + re.escape(boundary) + rb"(--)?([ \t]*)(?=\r\n|\Z)"
    )
    markers: list[re.Match[bytes]] = []
    for match in delimiter.finditer(body):
        # A bare LF in binary data does not start a delimiter line.
        start = match.start()
        if start and not body.endswith(b"\r\n", 0, start):
            continue
        if markers:
            _validate_part(body, markers[-1].end() + 2, start - 2)
        markers.append(match)
        if match[1]:
            break
    else:
        raise ValueError("Missing closing boundary")
    if len(markers) < 2:
        raise ValueError("Missing opening boundary")

    # Sanic 25.12 splits even inside headers and file data. Only
    # rewrite boundaries when collisions or padding require it.
    if (
        boundary.strip(b"-")
        and body.count(boundary) == len(markers)
        and not any(marker[2] for marker in markers)
    ):
        form, files = request.form, request.files
        if form is None or files is None:
            raise ValueError("Invalid multipart form")
        return form, files

    replacement = token_hex(16).encode()
    while replacement in body:
        replacement = token_hex(16).encode()
    view = memoryview(body)
    parts = []
    for left, right in pairwise(markers):
        start, end = left.end(), right.start()
        parts.append(view[start:end])
    marker = b"--" + replacement
    normalized = marker + marker.join(parts) + marker + b"--\r\n"
    return _parse_form(normalized, replacement)


@app.post("/upload")
async def upload(request: Request) -> HTTPResponse:
    """Return the first byte, last byte, and SHA-256 of one file."""
    if _media_type(request) != "multipart/form-data":
        return empty(415)
    try:
        form, uploaded = _multipart_form(request)
    except ValueError, LookupError, TypeError:
        return empty(400)
    if form.getlist("file"):
        return empty(400)
    files = [file for file in uploaded.getlist("file") if file.name]
    if len(files) != 1:
        return empty(400)
    data = files[0].body
    return _json_response(
        {
            "first_byte": data[0] if data else None,
            "last_byte": data[-1] if data else None,
            "checksum": sha256(data).hexdigest(),
        }
    )


if __name__ == "__main__":
    workers = multiprocessing.cpu_count()
    app.run(
        host="0.0.0.0",
        port=3000,
        workers=workers,
        debug=False,
        access_log=False,
    )
