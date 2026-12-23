import json
import logging
import multiprocessing
import re
from decimal import Decimal, InvalidOperation
from email import policy
from hashlib import sha256
from secrets import token_hex
from urllib.parse import parse_qsl, unquote

from sanic import Sanic
from sanic.headers import parse_content_header
from sanic.request import parse_multipart_form
from sanic.response import empty, raw, text

# Apply to the native server and every ASGI worker, including error logs.
logging.disable(logging.CRITICAL)
app = Sanic("benchmark")
app.config.ACCESS_LOG = False

JSON_TYPES = ("application/json", "text/x-json", "application/jsonrequest")
TOKEN = r"[!#$%&'*+.^_`|~0-9A-Za-z-]+"
JSON_SUFFIX = re.compile(rf"{TOKEN}/{TOKEN}\+json")
BOUNDARY = re.compile(r"[0-9A-Za-z'()+_,./:=? -]{0,69}[0-9A-Za-z'()+_,./:=?-]")


async def asgi_app(scope, receive, send):
    async def send_response(message):
        if message["type"] == "http.response.start":
            message["headers"] = list(message.get("headers", ()))
        await send(message)

    await app(scope, receive, send_response)


def json_response(data):
    body = json.dumps(data, separators=(",", ":")).encode()
    return raw(body, content_type="application/json")


def media_type(request):
    return request.headers.get("content-type", "").split(";", 1)[0].strip().lower()


def reject_constant(value):
    raise ValueError(value)


@app.get("/")
async def index(request):
    return text("")


@app.get("/user/<id:str>")
async def user_info(request, id):
    id = unquote(id)
    if not re.fullmatch("[0-9]{8}", id):
        return empty(400)
    return json_response({"id": id})


@app.post("/user")
async def user(request):
    return text("")


@app.get("/serialization")
async def serialization(request):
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
    return json_response([{"seed": seed} for _ in range(100)])


@app.post("/deserialization")
async def deserialization(request):
    media = media_type(request)
    if media not in JSON_TYPES and not JSON_SUFFIX.fullmatch(media):
        return empty(415)
    if request.query_string:
        return empty(400)
    try:
        data = json.loads(
            request.body, parse_float=Decimal, parse_constant=reject_constant
        )
        items = data.get("items") if isinstance(data, dict) else None
        if not isinstance(items, list) or len(items) != 100:
            return empty(400)
        checksum = 0
        for item in items:
            value = item.get("id") if isinstance(item, dict) else None
            if type(value) not in (int, Decimal) or not 0 <= value <= 1_000_000:
                return empty(400)
            if value != int(value):
                return empty(400)
            checksum += int(value)
    except (ValueError, InvalidOperation, RecursionError):
        return empty(400)
    return json_response({"count": len(items), "checksum": checksum})


def validate_part(body, start, end):
    header_end = body.find(b"\r\n\r\n", start, end)
    if header_end < 0:
        raise ValueError("Incomplete part headers")
    disposition = None
    for line in body[start:header_end].decode().split("\r\n"):
        name, sep, value = line.partition(":")
        if not sep or not re.fullmatch(TOKEN, name) or "\n" in value or "\r" in value:
            raise ValueError("Malformed part header")
        if name.lower() == "content-disposition":
            if disposition is not None:
                raise ValueError("Duplicate Content-Disposition")
            disposition, params = parse_content_header(value.strip())
            if disposition != "form-data" or "name" not in params:
                raise ValueError("Invalid Content-Disposition")
    if disposition is None:
        raise ValueError("Missing Content-Disposition")


def multipart_form(request):
    content_type = request.headers["content-type"]
    header = policy.default.header_factory("Content-Type", content_type)
    value = header.params.get("boundary", "")
    if header.defects or not BOUNDARY.fullmatch(value):
        raise ValueError("Invalid boundary")

    body = request.body
    boundary = value.encode("ascii")
    delimiter = re.compile(rb"--" + re.escape(boundary) + rb"(--)?([ \t]*)(?=\r\n|\Z)")
    markers = []
    for match in delimiter.finditer(body):
        # A bare LF can occur in binary data. Only CRLF begins a delimiter line.
        if match.start() and body[match.start() - 2 : match.start()] != b"\r\n":
            continue
        if markers:
            validate_part(body, markers[-1].end() + 2, match.start() - 2)
        markers.append(match)
        if match[1]:
            break
    else:
        raise ValueError("Missing closing boundary")
    if len(markers) < 2:
        raise ValueError("Missing opening boundary")

    # Sanic 25.12 splits on the raw boundary, even inside headers and file data.
    # Use request.files directly unless a collision or padding needs normalization.
    if (
        boundary.strip(b"-")
        and body.count(boundary) == len(markers)
        and not any(m[2] for m in markers)
    ):
        return request.form, request.files

    replacement = token_hex(16).encode()
    while replacement in body:
        replacement = token_hex(16).encode()
    view = memoryview(body)
    parts = [view[a.end() : b.start()] for a, b in zip(markers, markers[1:])]
    marker = b"--" + replacement
    normalized = marker + marker.join(parts) + marker + b"--\r\n"
    return parse_multipart_form(normalized, replacement)


@app.post("/upload")
async def upload(request):
    if media_type(request) != "multipart/form-data":
        return empty(415)
    try:
        form, uploaded = multipart_form(request)
    except (ValueError, LookupError, TypeError):
        return empty(400)
    if form.getlist("file"):
        return empty(400)
    files = [f for f in uploaded.getlist("file") if f.name != ""]
    if len(files) != 1:
        return empty(400)
    data = files[0].body
    return json_response(
        {
            "first_byte": data[0] if data else None,
            "last_byte": data[-1] if data else None,
            "checksum": sha256(data).hexdigest(),
        }
    )


if __name__ == "__main__":
    workers = multiprocessing.cpu_count()
    app.run(host="0.0.0.0", port=3000, workers=workers, debug=False, access_log=False)
