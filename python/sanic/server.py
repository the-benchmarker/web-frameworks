import json
import multiprocessing
import re
from decimal import Decimal, InvalidOperation
from email import policy
from email.parser import BytesParser
from hashlib import sha256
from urllib.parse import parse_qsl, unquote

from sanic import Sanic
from sanic.request import parse_multipart_form
from sanic.response import empty, raw, text

app = Sanic("benchmark")

JSON_TYPES = ("application/json", "text/x-json", "application/jsonrequest")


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
    if media not in JSON_TYPES and not re.fullmatch(r"[^/\s]+/[^/\s]+\+json", media):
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


@app.post("/upload")
async def upload(request):
    if media_type(request) != "multipart/form-data":
        return empty(415)
    try:
        content_type = request.headers["content-type"]
        message = BytesParser(policy=policy.default).parsebytes(
            b"Content-Type: " + content_type.encode("ascii") + b"\r\n\r\n" + request.body
        )
        boundary = message.get_boundary()
        if (
            not boundary
            or not re.fullmatch(r"[0-9A-Za-z'()+_,./:=? -]{0,69}[0-9A-Za-z'()+_,./:=?-]", boundary)
            or not message.is_multipart()
            or message.defects
            or any(part.defects for part in message.iter_parts())
        ):
            return empty(400)
        replacement = b"sanic-multipart-boundary"
        while replacement in request.body:
            replacement += b"x"
        delimiter = re.compile(
            rb"(?m)^--" + re.escape(boundary.encode("ascii")) + rb"(?=--(?:\r\n|$)|\r\n)"
        )
        body = delimiter.sub(b"--" + replacement, request.body)
        request.parsed_form, request.parsed_files = parse_multipart_form(body, replacement)
        files = [f for f in request.files.getlist("file") if f.name != ""]
        if request.form.getlist("file"):
            return empty(400)
    except Exception:
        return empty(400)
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
