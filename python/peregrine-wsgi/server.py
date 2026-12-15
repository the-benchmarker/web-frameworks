import hashlib
import json
import math
from urllib.parse import unquote_plus

_JSON_HEADERS = [("Content-Type", "application/json")]


def _is_eight_ascii_digits(s: str) -> bool:
    return len(s) == 8 and s.isascii() and s.isdigit()


def _parse_seed_query(raw_query: str) -> str | None:
    if not raw_query or "&" in raw_query or "=" not in raw_query:
        return None
    raw_k, raw_v = raw_query.split("=", 1)
    key = unquote_plus(raw_k)
    val = unquote_plus(raw_v)
    if (
        key != "seed"
        or len(val) != 8
        or not val.isascii()
        or not val.isalpha()
        or not val.islower()
    ):
        return None
    return val


def _is_json_content_type(ct: str) -> bool:
    if not ct:
        return False
    media = ct.split(";", 1)[0].strip().lower()
    if media in ("application/json", "text/x-json", "application/jsonrequest"):
        return True
    if media.endswith("+json"):
        slash = media.find("/")
        return slash > 0 and slash + 1 < len(media) - 5
    return False


def _extract_multipart_boundary(ct: str) -> tuple[int, bytes | None]:
    if not ct:
        return 415, None
    parts = ct.split(";")
    media = parts[0].strip().lower()
    if media != "multipart/form-data":
        return 415, None
    for param in parts[1:]:
        eq = param.find("=")
        if eq == -1:
            continue
        k = param[:eq].strip().lower()
        if k == "boundary":
            v = param[eq + 1 :].strip()
            if len(v) >= 2 and v[0] == '"' and v[-1] == '"':
                v = v[1:-1]
            if not v:
                return 400, None
            return 200, v.encode("latin-1")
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


def _read_body(environ) -> bytes:
    stream = environ["wsgi.input"]
    cl = environ.get("CONTENT_LENGTH")
    if cl:
        return stream.read(int(cl))
    return stream.read()


def app(environ, start_response):
    path = environ["PATH_INFO"]
    method = environ["REQUEST_METHOD"]

    if method == "GET":
        if path == "/":
            start_response("200 OK", [])
            return [b""]

        if path.startswith("/user/"):
            user_id = path[6:]
            if "/" not in user_id and _is_eight_ascii_digits(user_id):
                start_response("200 OK", _JSON_HEADERS)
                return [json.dumps({"id": user_id}, separators=(",", ":")).encode()]
            start_response("400 Bad Request", [])
            return [b""]

        if path == "/serialization":
            seed = _parse_seed_query(environ.get("QUERY_STRING", ""))
            if seed is None:
                start_response("400 Bad Request", [])
                return [b""]
            start_response("200 OK", _JSON_HEADERS)
            return [
                json.dumps(
                    [{"seed": seed} for _ in range(100)], separators=(",", ":")
                ).encode()
            ]

    elif method == "POST":
        if path == "/user":
            start_response("200 OK", [])
            return [b""]

        if path == "/deserialization":
            ct = environ.get("CONTENT_TYPE", "")
            if not _is_json_content_type(ct):
                start_response("415 Unsupported Media Type", [])
                return [b""]
            if environ.get("QUERY_STRING", ""):
                start_response("400 Bad Request", [])
                return [b""]
            checksum = _validate_deserialization(_read_body(environ))
            if checksum is None:
                start_response("400 Bad Request", [])
                return [b""]
            start_response("200 OK", _JSON_HEADERS)
            return [
                json.dumps(
                    {"count": 100, "checksum": checksum}, separators=(",", ":")
                ).encode()
            ]

        if path == "/upload":
            ct = environ.get("CONTENT_TYPE", "")
            status, boundary = _extract_multipart_boundary(ct)
            if status != 200 or boundary is None:
                start_response(
                    (
                        "415 Unsupported Media Type"
                        if status == 415
                        else "400 Bad Request"
                    ),
                    [],
                )
                return [b""]
            file_bytes = _parse_multipart_upload(_read_body(environ), boundary)
            if file_bytes is None:
                start_response("400 Bad Request", [])
                return [b""]
            first_byte = file_bytes[0] if file_bytes else None
            last_byte = file_bytes[-1] if file_bytes else None
            checksum = hashlib.sha256(file_bytes).hexdigest()
            start_response("200 OK", _JSON_HEADERS)
            return [
                json.dumps(
                    {
                        "first_byte": first_byte,
                        "last_byte": last_byte,
                        "checksum": checksum,
                    },
                    separators=(",", ":"),
                ).encode()
            ]

    start_response("404 Not Found", [])
    return [b""]
