import json
import re
from decimal import Decimal, InvalidOperation
from hashlib import sha256
from urllib.parse import parse_qsl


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


# Multipart helpers adapted from the benchmark's Weft entry (MIT, see LICENSE):
# https://github.com/the-benchmarker/web-frameworks/blob/40bdc22d9aaefc070dc8c9634001f89e02489790/python/weft/server.py
def _extract_multipart_boundary(ct: bytes | None) -> tuple[int, bytes | None]:
    if not ct:
        return 415, None
    parts = ct.split(b";")
    if parts[0].strip().lower() != b"multipart/form-data":
        return 415, None
    for param in parts[1:]:
        eq = param.find(b"=")
        if eq == -1:
            continue
        if param[:eq].strip().lower() == b"boundary":
            v = param[eq + 1 :].strip()
            if len(v) >= 2 and v[0:1] == b'"' and v[-1:] == b'"':
                v = v[1:-1]
            if not v:
                return 400, None
            return 200, v
    return 400, None


def _parse_content_disposition(header_val: bytes) -> tuple[str | None, str | None]:
    name = None
    filename = None
    for param in header_val.split(b";")[1:]:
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


def upload(body, boundary):
    if not re.fullmatch(
        rb"[a-zA-Z0-9'()+_,./:=? -]{1,70}", boundary
    ) or boundary.endswith(b" "):
        raise ValueError
    data = _parse_multipart_upload(body, boundary)
    if data is None:
        raise ValueError
    return {
        "first_byte": data[0] if data else None,
        "last_byte": data[-1] if data else None,
        "checksum": sha256(data).hexdigest(),
    }


def handle_post(path, query, content_type, body):
    if path == "/upload":
        status, boundary = _extract_multipart_boundary(content_type.encode("utf-8"))
        if boundary is None:
            return status, None
        return 200, upload(body, boundary)

    media = content_type.split(";", 1)[0].strip().lower()
    if media not in (
        "application/json",
        "text/x-json",
        "application/jsonrequest",
    ) and not re.fullmatch(r"[^/\s]+/[^/\s]+\+json", media):
        return 415, None
    if query:
        return 400, None
    return 200, deserialize(body)


async def app(scope, proto):
    if scope.proto != "http":
        return

    method = scope.method
    path = scope.path
    if (method == "GET" and path == "/") or (method == "POST" and path == "/user"):
        proto.response_empty(200, [])
        return

    try:
        if method == "GET" and re.fullmatch("/user/[0-9]{8}", path):
            status, data = 200, {"id": path[6:]}
        elif method == "GET" and path == "/serialization":
            status, data = 200, serialize(scope.query_string)
        elif method == "POST" and path in ("/deserialization", "/upload"):
            status, data = handle_post(
                path,
                scope.query_string,
                scope.headers.get("content-type", ""),
                await proto(),
            )
        else:
            status, data = 404, None
    except (ValueError, InvalidOperation):
        status, data = 400, None

    if data is None:
        proto.response_empty(status, [])
    else:
        body = json.dumps(data, separators=(",", ":")).encode()
        proto.response_bytes(200, [("content-type", "application/json")], body)
