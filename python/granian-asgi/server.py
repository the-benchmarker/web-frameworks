import json
import re
from decimal import Decimal, InvalidOperation
from hashlib import sha256
from urllib.parse import parse_qsl

from multipart import MultipartSegment, PushMultipartParser, parse_options_header


def serialize(query):
    params = parse_qsl(
        query, keep_blank_values=True, strict_parsing=True, max_num_fields=1
    )
    if not params:
        raise ValueError
    name, seed = params[0]
    if name != "seed" or not re.fullmatch("[a-z]{8}", seed):
        raise ValueError
    return [{"seed": seed} for _ in range(100)]


def reject_constant(value):
    raise ValueError(value)


def deserialize(body):
    data = json.loads(body, parse_float=Decimal, parse_constant=reject_constant)
    items = data.get("items") if isinstance(data, dict) else None
    if not isinstance(items, list) or len(items) != 100:
        raise ValueError
    checksum = 0
    for item in items:
        value = item.get("id") if isinstance(item, dict) else None
        if type(value) not in (int, Decimal) or not 0 <= value <= 1_000_000:
            raise ValueError
        if value != int(value):
            raise ValueError
        checksum += int(value)
    return {"count": len(items), "checksum": checksum}


def upload(body, boundary):
    if not re.fullmatch(
        r"[a-zA-Z0-9'()+_,./:=? -]{1,70}", boundary
    ) or boundary.endswith(" "):
        raise ValueError
    data = None
    selected = False
    with PushMultipartParser(boundary, strict=True) as parser:
        for event in parser.parse(body):
            if isinstance(event, MultipartSegment):
                selected = event.name == "file" and event.filename != ""
                if selected:
                    if event.filename is None or data is not None:
                        raise ValueError
                    data = bytearray()
            elif selected and event:
                data.extend(event)
    if data is None:
        raise ValueError
    return {
        "first_byte": data[0] if data else None,
        "last_byte": data[-1] if data else None,
        "checksum": sha256(data).hexdigest(),
    }


def handle_post(path, query, content_type, body):
    media, options = parse_options_header(content_type)
    if path == "/upload":
        if media != "multipart/form-data":
            return 415, None
        return 200, upload(body, options.get("boundary", ""))

    if media not in (
        "application/json",
        "text/x-json",
        "application/jsonrequest",
    ) and not re.fullmatch(r"[^/\s]+/[^/\s]+\+json", media):
        return 415, None
    if query:
        return 400, None
    return 200, deserialize(body)


async def app(scope, receive, send):
    if scope["type"] == "lifespan":
        await receive()
        await send({"type": "lifespan.startup.complete"})
        await receive()
        await send({"type": "lifespan.shutdown.complete"})
        return
    if scope["type"] != "http":
        return

    method = scope["method"]
    path = scope["path"]
    try:
        if (method == "GET" and path == "/") or (method == "POST" and path == "/user"):
            status, data = 200, None
        elif method == "GET" and re.fullmatch("/user/[0-9]{8}", path):
            status, data = 200, {"id": path[6:]}
        elif method == "GET" and path == "/serialization":
            status, data = 200, serialize(scope["query_string"].decode())
        elif method == "POST" and path in ("/deserialization", "/upload"):
            content_type = (
                dict(scope["headers"]).get(b"content-type", b"").decode("latin-1")
            )
            body = bytearray()
            while True:
                message = await receive()
                if message["type"] == "http.disconnect":
                    return
                body.extend(message["body"])
                if not message.get("more_body"):
                    break
            status, data = handle_post(path, scope["query_string"], content_type, body)
        else:
            status, data = 404, None
    except (ValueError, InvalidOperation):
        status, data = 400, None

    headers = [(b"content-type", b"application/json")] if data is not None else []
    body = json.dumps(data, separators=(",", ":")).encode() if data is not None else b""
    await send({"type": "http.response.start", "status": status, "headers": headers})
    await send({"type": "http.response.body", "body": body})
