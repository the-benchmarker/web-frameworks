import hashlib
import json
import math
from urllib.parse import unquote_plus

from blacksheep import Application, Request, Response
from blacksheep.server.responses import json as json_response

app = Application()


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


@app.router.get("/")
async def home(_) -> Response:
    return Response(200)


@app.router.get("/user/:id")
async def user_info(_, id: str) -> Response:
    if not _is_eight_ascii_digits(id):
        return Response(400)
    return json_response({"id": id})


@app.router.post("/user")
async def user(_) -> Response:
    return Response(200)


@app.router.get("/serialization")
async def serialization(request: Request) -> Response:
    raw_query = request.url.query or b""
    seed = _parse_seed_query(raw_query)
    if seed is None:
        return Response(400)
    return json_response([{"seed": seed} for _ in range(100)])


@app.router.post("/deserialization")
async def deserialization(request: Request) -> Response:
    if not _is_json_content_type(request.content_type()):
        await request.read()
        return Response(415)
    if request.url.query:
        await request.read()
        return Response(400)
    body = await request.read() or b""
    checksum = _validate_deserialization(body)
    if checksum is None:
        return Response(400)
    return json_response({"count": 100, "checksum": checksum})


@app.router.post("/upload")
async def upload(request: Request) -> Response:
    status, boundary = _extract_multipart_boundary(request.content_type())
    if status != 200 or boundary is None:
        await request.read()
        return Response(status)
    body = await request.read() or b""
    selected = _parse_multipart_upload(body, boundary)
    if selected is None:
        return Response(400)

    first_byte = selected[0] if selected else None
    last_byte = selected[-1] if selected else None
    checksum = hashlib.sha256(selected).hexdigest()
    return json_response(
        {"first_byte": first_byte, "last_byte": last_byte, "checksum": checksum}
    )
