"""Serve the six v2 benchmark routes with fastpysgi (ASGI interface).

Self-contained raw ASGI application: routing, validation, JSON, and
multipart handling follow SCENARIO.md (v2 six-route scenario).
"""

import hashlib
import json
import re
from decimal import Decimal, InvalidOperation
from urllib.parse import parse_qsl

ITEM_COUNT = 100
MAX_ITEM_ID = 1_000_000

JSON_TYPES = ("application/json", "text/x-json", "application/jsonrequest")
BOUNDARY = re.compile(r"[0-9A-Za-z'()+_,./:=? -]{1,70}")


def media_type(value):
    return (value or "").split(";", 1)[0].strip().lower()


def json_type(value):
    media = media_type(value)
    return media in JSON_TYPES or media.endswith("+json")


def valid_id(value):
    return isinstance(value, str) and re.fullmatch(r"[0-9]{8}", value) is not None


def seed_from_query(query):
    pairs = parse_qsl(query, keep_blank_values=True)
    if len(pairs) != 1 or pairs[0][0] != "seed":
        raise ValueError("invalid query")
    seed = pairs[0][1]
    if not re.fullmatch(r"[a-z]{8}", seed):
        raise ValueError("invalid seed")
    return seed


def _reject_constant(value):
    """Reject NaN and infinities, which are invalid in JSON."""
    raise ValueError(value)


def deserialize(raw):
    body = json.loads(raw, parse_float=Decimal, parse_constant=_reject_constant)
    if not isinstance(body, dict) or not isinstance(body.get("items"), list) or len(body["items"]) != ITEM_COUNT:
        raise ValueError("invalid items")
    checksum = 0
    for item in body["items"]:
        value = item.get("id") if isinstance(item, dict) else None
        # Exclude JSON booleans because bool is a subclass of int.
        if isinstance(value, bool) or not isinstance(value, (int, Decimal)):
            raise ValueError("invalid id")
        if not 0 <= value <= MAX_ITEM_ID or value != int(value):
            raise ValueError("invalid id")
        checksum += int(value)
    return {"count": ITEM_COUNT, "checksum": checksum}


def boundary_from(content_type):
    match = re.search(r'boundary=(?:"([^"]*)"|([^;]*))', content_type or "")
    if not match:
        raise ValueError("missing boundary")
    boundary = match.group(1) if match.group(1) is not None else match.group(2)
    if not BOUNDARY.fullmatch(boundary or "") or boundary.endswith(" "):
        raise ValueError("invalid boundary")
    return boundary.encode("ascii")


def parse_multipart_file(body, boundary):
    """Return the bytes of the single file part named 'file'.

    Splits on the CRLF-prefixed delimiter so boundary-like byte sequences
    inside file data stay intact. Returns None unless exactly one part named
    'file' carries a non-empty filename.
    """
    delimiter = b"--" + boundary
    segments = body.split(b"\r\n" + delimiter)
    if not segments[0].startswith(delimiter):
        return None
    segments[0] = segments[0][len(delimiter):]

    file_data = None
    file_count = 0
    for part in segments:
        if part.startswith(b"--"):
            break
        if part.startswith(b"\r\n"):
            part = part[2:]
        header_end = part.find(b"\r\n\r\n")
        if header_end < 0:
            continue
        headers = part[:header_end]
        if b'name="file"' not in headers:
            continue
        fn_start = headers.find(b'filename="')
        if fn_start < 0:
            # A text field named 'file' cannot supply the file.
            continue
        fn_start += 10
        fn_end = headers.find(b'"', fn_start)
        if fn_end <= fn_start:
            # filename="" is an unselected file input.
            continue
        file_count += 1
        if file_count == 1:
            file_data = part[header_end + 4:]
    if file_count != 1 or file_data is None:
        return None
    return file_data


def upload_result(content_type, body):
    if media_type(content_type) != "multipart/form-data":
        return 415, b""
    try:
        boundary = boundary_from(content_type)
        data = parse_multipart_file(body, boundary)
        if data is None:
            raise ValueError("missing file")
    except (ValueError, UnicodeError):
        return 400, b""
    value = {
        "first_byte": data[0] if data else None,
        "last_byte": data[-1] if data else None,
        "checksum": hashlib.sha256(data).hexdigest(),
    }
    return 200, json.dumps(value, separators=(",", ":")).encode()


def json_response(value):
    return 200, json.dumps(value, separators=(",", ":")).encode()


async def read_body(receive):
    chunks = []
    while True:
        message = await receive()
        if message["type"] == "http.disconnect":
            return None
        chunks.append(message.get("body", b""))
        if not message.get("more_body", False):
            return b"".join(chunks)


async def respond(send, status, body=b"", content_type=None):
    headers = []
    if content_type is not None:
        headers.append([b"content-type", content_type.encode()])
    await send({"type": "http.response.start", "status": status, "headers": headers})
    await send({"type": "http.response.body", "body": body, "more_body": False})


async def app(scope, receive, send):
    if scope["type"] != "http":
        return

    # Consume the whole request body before responding: answering early
    # leaves the client writing a chunked body into a closed connection.
    body = await read_body(receive)
    if body is None:
        return

    path = scope["path"]
    method = scope.get("method", "")
    query = scope.get("query_string", b"").decode("ascii", "replace")
    headers = {k.lower(): v for k, v in scope.get("headers", [])}
    content_type = headers.get(b"content-type", b"").decode("latin-1")

    if method == "GET":
        if path == "/":
            await respond(send, 200)
            return
        if path == "/serialization":
            try:
                seed = seed_from_query(query)
            except ValueError:
                await respond(send, 400)
                return
            await respond(send, *json_response([{"seed": seed} for _ in range(ITEM_COUNT)]), content_type="application/json")
            return
        if path.startswith("/user/") and "/" not in path[6:]:
            user_id = path[6:]
            if not valid_id(user_id):
                await respond(send, 400)
                return
            await respond(send, *json_response({"id": user_id}), content_type="application/json")
            return
    elif method == "POST":
        if path == "/user":
            await respond(send, 200)
            return
        if path == "/deserialization":
            # Check the media type before parsing the body.
            if not json_type(content_type):
                await respond(send, 415)
                return
            if query:
                await respond(send, 400)
                return
            try:
                result = deserialize(body)
            except (ValueError, TypeError, InvalidOperation, RecursionError):
                await respond(send, 400)
                return
            await respond(send, *json_response(result), content_type="application/json")
            return
        if path == "/upload":
            if media_type(content_type) != "multipart/form-data":
                await respond(send, 415)
                return
            status, payload = upload_result(content_type, body)
            if status == 200:
                await respond(send, status, payload, content_type="application/json")
            else:
                await respond(send, status)
            return

    await respond(send, 404)


if __name__ == "__main__":
    import optparse

    import fastpysgi

    parser = optparse.OptionParser("usage: %prog [options]", add_help_option=False)
    parser.add_option("-h", "--host", dest="host", default="0.0.0.0", type="string")
    parser.add_option("-p", "--port", dest="port", default=3000, type="int")
    parser.add_option("-w", "--workers", dest="workers", default=0, type="int")
    opt, args = parser.parse_args()

    workers = opt.workers
    if workers <= 0:
        import multiprocessing

        workers = multiprocessing.cpu_count()

    fastpysgi.run(app, opt.host, opt.port, workers=workers)
