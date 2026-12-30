import hashlib
import json
import math
import re
from urllib.parse import unquote, unquote_plus

_JSON_HEADERS = [[b"content-type", b"application/json"]]
_EMPTY_HEADERS = []
_BOUNDARY_RE = re.compile(rb"[0-9A-Za-z'()+_,./:=? -]{1,70}")

def _is_eight_ascii_digits(s: str) -> bool:
    return len(s) == 8 and s.isascii() and s.isdigit()

def _parse_seed_query(raw_query: bytes) -> str | None:
    if not raw_query or b"&" in raw_query or b"=" not in raw_query:
        return None
    raw_k, raw_v = raw_query.split(b"=", 1)
    try:
        key = unquote_plus(raw_k.decode("ascii"))
        val = unquote_plus(raw_v.decode("ascii"))
    except UnicodeDecodeError:
        return None
    if (
        key != "seed"
        or len(val) != 8
        or not val.isascii()
        or not val.isalpha()
        or not val.islower()
    ):
        return None
    return val

def _get_header(headers: list, name: bytes) -> bytes | None:
    for k, v in headers:
        if k.lower() == name:
            return v
    return None

def _is_json_content_type(ct: bytes | None) -> bool:
    if not ct:
        return False
    media = ct.split(b";", 1)[0].strip().lower()
    if media in (b"application/json", b"text/x-json", b"application/jsonrequest"):
        return True
    if media.endswith(b"+json"):
        slash = media.find(b"/")
        return slash > 0 and slash + 1 < len(media) - 5
    return False

def _extract_multipart_boundary(ct: bytes | None) -> tuple[int, bytes | None]:
    if not ct:
        return 415, None
    parts = ct.split(b";")
    media = parts[0].strip().lower()
    if media != b"multipart/form-data":
        return 415, None
    for param in parts[1:]:
        eq = param.find(b"=")
        if eq == -1:
            continue
        k = param[:eq].strip().lower()
        if k == b"boundary":
            v = param[eq + 1 :].strip()
            if len(v) >= 2 and v[0:1] == b'"' and v[-1:] == b'"':
                v = v[1:-1]
            if not v:
                return 400, None
            # RFC 2046 boundary: 1-70 chars from the allowed set, no trailing space.
            if not _BOUNDARY_RE.fullmatch(v) or v.endswith(b" "):
                return 400, None
            return 200, v
    return 400, None

def _parse_content_disposition(header_val: bytes) -> tuple[str | None, str | None]:
    name = None
    filename = None
    parts = header_val.split(b";")
    for param in parts[1:]:
        eq = param.find(b"=")
        if eq == -1:
            continue
        k = param[:eq].strip().lower()
        v = param[eq + 1 :].strip()
        if len(v) >= 2 and v[0:1] == b'"' and v[-1:] == b'"':
            v = v[1:-1]
        if k == b"name":
            name = v.decode("latin-1")
        elif k == b"filename":
            filename = v.decode("latin-1")
    return name, filename

def _parse_multipart_upload(body: bytes, boundary: bytes) -> bytes | None:
    delim = b"--" + boundary
    if not body.startswith(delim + b"\r\n"):
        return None
    pos = len(delim) + 2
    search_token = b"\r\n" + delim
    token_len = len(search_token)
    body_len = len(body)
    found_file: bytes | None = None

    while True:
        hdr_end = body.find(b"\r\n\r\n", pos)
        if hdr_end == -1:
            return None
        raw_headers = body[pos:hdr_end]
        part_name = None
        part_filename = None
        for line in raw_headers.split(b"\r\n"):
            colon = line.find(b":")
            if colon == -1:
                continue
            if line[:colon].strip().lower() == b"content-disposition":
                part_name, part_filename = _parse_content_disposition(line[colon + 1 :])

        data_start = hdr_end + 4
        scan = data_start
        next_delim_pos = -1
        is_end = False
        while True:
            idx = body.find(search_token, scan)
            if idx == -1:
                return None
            after = idx + token_len
            if after + 2 <= body_len and body[after : after + 2] == b"--":
                next_delim_pos = idx
                is_end = True
                break
            if after + 2 <= body_len and body[after : after + 2] == b"\r\n":
                next_delim_pos = idx
                is_end = False
                break
            scan = idx + 1

        part_data = body[data_start:next_delim_pos]
        if part_name == "file":
            if part_filename is None:
                return None
            if part_filename != "":
                if found_file is not None:
                    return None
                found_file = part_data

        if is_end:
            return found_file
        pos = next_delim_pos + token_len + 2

def _reject_json_constant(_: str):
    raise ValueError("non-finite JSON constant")

def _validate_deserialization(body: bytes) -> int | None:
    if not body:
        return None
    try:
        data = json.loads(body, parse_constant=_reject_json_constant)
    except Exception:
        return None
    if type(data) is not dict:
        return None
    items = data.get("items")
    if type(items) is not list or len(items) != 100:
        return None
    total = 0
    for item in items:
        if type(item) is not dict or "id" not in item:
            return None
        v = item["id"]
        tv = type(v)
        if tv is int:
            iv = v
        elif tv is float and math.isfinite(v) and v.is_integer():
            iv = int(v)
        else:
            return None
        if iv < 0 or iv > 1_000_000:
            return None
        total += iv
    return total

async def _read_body(receive) -> bytes:
    chunks = []
    while True:
        message = await receive()
        body = message.get("body", b"")
        if body:
            chunks.append(body)
        if not message.get("more_body", False):
            break
    if not chunks:
        return b""
    return chunks[0] if len(chunks) == 1 else b"".join(chunks)

async def _send_empty(send, status: int) -> None:
    await send(
        {"type": "http.response.start", "status": status, "headers": _EMPTY_HEADERS}
    )
    await send({"type": "http.response.body", "body": b""})

async def _send_json(send, payload: bytes) -> None:
    await send({"type": "http.response.start", "status": 200, "headers": _JSON_HEADERS})
    await send({"type": "http.response.body", "body": payload})

async def app(scope, receive, send):
    if scope["type"] != "http":
        return

    path = scope["path"]
    method = scope["method"]

    if method == "GET":
        if path == "/":
            await _send_empty(send, 200)
            return

        if path.startswith("/user/"):
            user_id = path[6:]
            if "/" not in user_id and _is_eight_ascii_digits(user_id):
                await _send_json(
                    send, json.dumps({"id": user_id}, separators=(",", ":")).encode()
                )
                return
            await _send_empty(send, 400)
            return

        if path == "/serialization":
            seed = _parse_seed_query(scope.get("query_string", b""))
            if seed is None:
                await _send_empty(send, 400)
                return
            payload = json.dumps(
                [{"seed": seed} for _ in range(100)], separators=(",", ":")
            ).encode()
            await _send_json(send, payload)
            return

    elif method == "POST":
        if path == "/user":
            await _send_empty(send, 200)
            return

        if path == "/deserialization":
            ct = _get_header(scope.get("headers", ()), b"content-type")
            if not _is_json_content_type(ct):
                await _read_body(receive)
                await _send_empty(send, 415)
                return
            if scope.get("query_string", b""):
                await _read_body(receive)
                await _send_empty(send, 400)
                return
            body = await _read_body(receive)
            checksum = _validate_deserialization(body)
            if checksum is None:
                await _send_empty(send, 400)
                return
            payload = json.dumps(
                {"count": 100, "checksum": checksum}, separators=(",", ":")
            ).encode()
            await _send_json(send, payload)
            return

        if path == "/upload":
            ct = _get_header(scope.get("headers", ()), b"content-type")
            status, boundary = _extract_multipart_boundary(ct)
            if status != 200 or boundary is None:
                await _read_body(receive)
                await _send_empty(send, status)
                return
            body = await _read_body(receive)
            file_bytes = _parse_multipart_upload(body, boundary)
            if file_bytes is None:
                await _send_empty(send, 400)
                return
            first_byte = file_bytes[0] if file_bytes else None
            last_byte = file_bytes[-1] if file_bytes else None
            checksum = hashlib.sha256(file_bytes).hexdigest()
            payload = json.dumps(
                {
                    "first_byte": first_byte,
                    "last_byte": last_byte,
                    "checksum": checksum,
                },
                separators=(",", ":"),
            ).encode()
            await _send_json(send, payload)
            return

    await _send_empty(send, 404)
