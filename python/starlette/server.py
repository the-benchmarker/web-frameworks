import hashlib
import json
import re
from decimal import Decimal, InvalidOperation

from starlette.applications import Starlette
from starlette.datastructures import UploadFile
from starlette.formparsers import (
    MultiPartException,
    MultiPartParser,
    parse_options_header,
)
from starlette.responses import JSONResponse, Response
from starlette.routing import Route

JSON_TYPES = {"application/json", "text/x-json", "application/jsonrequest"}
JSON_SUFFIX = re.compile(r"[!#$%&'*+.^_`|~0-9a-z-]+/[!#$%&'*+.^_`|~0-9a-z-]+\+json")
BOUNDARY = re.compile(rb"[0-9A-Za-z'()+_,./:=? -]{1,70}")


async def empty(request):
    return Response()


async def user(request):
    user_id = request.path_params["user_id"]
    if not re.fullmatch(r"[0-9]{8}", user_id):
        return Response(status_code=400)
    return JSONResponse({"id": user_id})


async def serialization(request):
    query = request.query_params
    seed = query.get("seed", "")
    if len(query.multi_items()) != 1 or not re.fullmatch(r"[a-z]{8}", seed):
        return Response(status_code=400)
    return JSONResponse([{"seed": seed} for _ in range(100)])


def reject_constant(value):
    raise ValueError(f"Invalid JSON constant: {value}")


async def deserialization(request):
    media = request.headers.get("content-type", "").partition(";")[0].strip().lower()
    if media not in JSON_TYPES and not JSON_SUFFIX.fullmatch(media):
        return Response(status_code=415)
    if request.query_params:
        return Response(status_code=400)

    # Request.json() cannot reject NaN/Infinity or preserve exact fractional IDs.
    try:
        body = json.loads(
            await request.body(), parse_float=Decimal, parse_constant=reject_constant
        )
    except (ValueError, RecursionError, InvalidOperation):
        return Response(status_code=400)

    items = body.get("items") if isinstance(body, dict) else None
    if not isinstance(items, list) or len(items) != 100:
        return Response(status_code=400)

    checksum = 0
    for item in items:
        value = item.get("id") if isinstance(item, dict) else None
        if type(value) not in (int, Decimal) or not 0 <= value <= 1_000_000:
            return Response(status_code=400)
        if value != int(value):
            return Response(status_code=400)
        checksum += int(value)
    return JSONResponse({"count": len(items), "checksum": checksum})


class UploadParser(MultiPartParser):
    complete = False

    def __init__(self, request):
        super().__init__(request.headers, self.checked_stream(request))

    def on_end(self):
        self.complete = True

    async def checked_stream(self, request):
        async for chunk in request.stream():
            yield chunk
        # Reject truncated trailing parts inside parse() so Starlette closes all files.
        if not self.complete:
            raise MultiPartException("Missing closing boundary")


async def upload(request):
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
            {"first_byte": first, "last_byte": last, "checksum": digest.hexdigest()}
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
