"""Serve the six benchmark routes with Starlette."""

import hashlib
import json
import re
from collections.abc import AsyncGenerator
from decimal import Decimal, InvalidOperation
from typing import Never

from starlette.applications import Starlette
from starlette.datastructures import UploadFile
from starlette.formparsers import (
    MultiPartException,
    MultiPartParser,
    parse_options_header,
)
from starlette.requests import Request
from starlette.responses import JSONResponse, Response
from starlette.routing import Route

JSON_TYPES = {"application/json", "text/x-json", "application/jsonrequest"}
JSON_SUFFIX = re.compile(
    r"[!#$%&'*+.^_`|~0-9a-z-]+/[!#$%&'*+.^_`|~0-9a-z-]+\+json"
)
BOUNDARY = re.compile(rb"[0-9A-Za-z'()+_,./:=? -]{1,70}")


async def empty(request: Request) -> Response:
    """Return an empty HTTP 200 response."""
    return Response()


async def user(request: Request) -> Response:
    """Validate and return the decoded user ID."""
    user_id = request.path_params["user_id"]
    if not re.fullmatch(r"[0-9]{8}", user_id):
        return Response(status_code=400)
    return JSONResponse({"id": user_id})


async def serialization(request: Request) -> Response:
    """Serialize 100 objects using the supplied seed."""
    query = request.query_params
    seed = query.get("seed", "")
    if len(query.multi_items()) != 1 or not re.fullmatch(r"[a-z]{8}", seed):
        return Response(status_code=400)
    return JSONResponse([{"seed": seed} for _ in range(100)])


def reject_constant(value: str) -> Never:
    """Reject non-standard JSON numeric constants."""
    raise ValueError(f"Invalid JSON constant: {value}")


async def deserialization(request: Request) -> Response:
    """Validate JSON items and return their count and checksum."""
    media = (
        request.headers.get("content-type", "")
        .partition(";")[0]
        .strip()
        .lower()
    )
    if media not in JSON_TYPES and not JSON_SUFFIX.fullmatch(media):
        return Response(status_code=415)
    if request.query_params:
        return Response(status_code=400)

    # Preserve exact fractional IDs and reject non-standard constants.
    try:
        body = json.loads(
            await request.body(),
            parse_float=Decimal,
            parse_constant=reject_constant,
        )
    except (ValueError, RecursionError, InvalidOperation) as _error:
        return Response(status_code=400)

    items = body.get("items") if isinstance(body, dict) else None
    if not isinstance(items, list) or len(items) != 100:
        return Response(status_code=400)

    checksum = 0
    for item in items:
        value = item.get("id") if isinstance(item, dict) else None
        if isinstance(value, bool) or not isinstance(value, (int, Decimal)):
            return Response(status_code=400)
        if not 0 <= value <= 1_000_000 or value != int(value):
            return Response(status_code=400)
        checksum += int(value)
    return JSONResponse({"count": len(items), "checksum": checksum})


class UploadParser(MultiPartParser):
    """Track whether the multipart stream has a closing boundary."""

    complete = False

    def __init__(self, request: Request) -> None:
        """Initialize the parser with a checked request stream."""
        super().__init__(request.headers, self.checked_stream(request))

    def on_end(self) -> None:
        """Record the closing multipart boundary."""
        self.complete = True

    async def checked_stream(self, request: Request) -> AsyncGenerator[bytes]:
        """Stream the body and reject incomplete multipart data."""
        async for chunk in request.stream():
            yield chunk
        # Raise inside parse() so Starlette closes partially uploaded files.
        if not self.complete:
            raise MultiPartException("Missing closing boundary")


async def upload(request: Request) -> Response:
    """Hash the single uploaded file and return its edge bytes."""
    media, params = parse_options_header(request.headers.get("content-type"))
    if media != b"multipart/form-data":
        return Response(status_code=415)
    boundary = params.get(b"boundary", b"")
    if not BOUNDARY.fullmatch(boundary) or boundary.endswith(b" "):
        return Response(status_code=400)

    try:
        form = await UploadParser(request).parse()
    except MultiPartException:
        return Response(status_code=400)

    try:
        selected = None
        for part in form.getlist("file"):
            if not isinstance(part, UploadFile):
                return Response(status_code=400)
            if part.filename == "":
                continue
            if selected is not None:
                return Response(status_code=400)
            selected = part
        if selected is None:
            return Response(status_code=400)

        digest = hashlib.sha256()
        first = last = None
        while chunk := await selected.read(64 * 1024):
            if first is None:
                first = chunk[0]
            last = chunk[-1]
            digest.update(chunk)
        return JSONResponse(
            {
                "first_byte": first,
                "last_byte": last,
                "checksum": digest.hexdigest(),
            }
        )
    finally:
        await form.close()


app = Starlette(
    routes=[
        Route("/", empty),
        Route("/user/{user_id}", user),
        Route("/user", empty, methods=["POST"]),
        Route("/serialization", serialization),
        Route("/deserialization", deserialization, methods=["POST"]),
        Route("/upload", upload, methods=["POST"]),
    ]
)
