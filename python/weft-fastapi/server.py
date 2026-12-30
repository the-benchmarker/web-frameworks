import hashlib
import json
import math
import re
from urllib.parse import unquote_plus

from fastapi import FastAPI, Request, Response
from fastapi.responses import JSONResponse
from starlette.datastructures import UploadFile
from weft.contrib.fastapi import accelerate

app = FastAPI(openapi_url=None, docs_url=None, redoc_url=None)
_BOUNDARY_RE = re.compile(r"[0-9A-Za-z'()+_,./:=? -]{1,70}")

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

def _is_json_content_type(ct: str | None) -> bool:
    if not ct:
        return False
    media = ct.split(";", 1)[0].strip().lower()
    if media in ("application/json", "text/x-json", "application/jsonrequest"):
        return True
    if media.endswith("+json"):
        slash = media.find("/")
        return slash > 0 and slash + 1 < len(media) - 5
    return False

def _extract_multipart_boundary(ct: str | None) -> tuple[int, str | None]:
    if not ct:
        return 415, None
    parts = ct.split(";")
    if parts[0].strip().lower() != "multipart/form-data":
        return 415, None
    for param in parts[1:]:
        eq = param.find("=")
        if eq == -1:
            continue
        if param[:eq].strip().lower() == "boundary":
            v = param[eq + 1 :].strip()
            if len(v) >= 2 and v[0] == '"' and v[-1] == '"':
                v = v[1:-1]
            if not v:
                return 400, None
            # RFC 2046 boundary: 1-70 chars from the allowed set, no trailing space.
            if not _BOUNDARY_RE.fullmatch(v) or v.endswith(" "):
                return 400, None
            return 200, v
    return 400, None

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

@app.get("/")
async def index():
    return Response(content=b"", status_code=200)

@app.get("/user/{id}")
async def get_user(id: str):
    if not _is_eight_ascii_digits(id):
        return Response(content=b"", status_code=400)
    return JSONResponse({"id": id})

@app.post("/user")
async def create_user():
    return Response(content=b"", status_code=200)

@app.get("/serialization")
async def serialization(request: Request):
    seed = _parse_seed_query(request.scope.get("query_string", b""))
    if seed is None:
        return Response(content=b"", status_code=400)
    return JSONResponse([{"seed": seed} for _ in range(100)])

@app.post("/deserialization")
async def deserialization(request: Request):
    if not _is_json_content_type(request.headers.get("content-type")):
        await request.body()
        return Response(content=b"", status_code=415)
    if request.scope.get("query_string", b""):
        await request.body()
        return Response(content=b"", status_code=400)
    body = await request.body()
    checksum = _validate_deserialization(body)
    if checksum is None:
        return Response(content=b"", status_code=400)
    return JSONResponse({"count": 100, "checksum": checksum})

@app.post("/upload")
async def upload(request: Request):
    status, boundary = _extract_multipart_boundary(request.headers.get("content-type"))
    if status != 200 or boundary is None:
        await request.body()
        return Response(content=b"", status_code=status)
    body = await request.body()
    end_delim = ("--" + boundary + "--").encode("latin-1")
    if not body or end_delim not in body:
        return Response(content=b"", status_code=400)
    form = None
    try:
        form = await request.form()
        parts = form.getlist("file")
        selected: UploadFile | None = None
        for part in parts:
            if not isinstance(part, UploadFile):
                return Response(content=b"", status_code=400)
            if not part.filename:
                continue
            if selected is not None:
                return Response(content=b"", status_code=400)
            selected = part
        if selected is None:
            return Response(content=b"", status_code=400)
        data = await selected.read()
    except Exception:
        return Response(content=b"", status_code=400)
    finally:
        if form is not None:
            await form.close()

    first_byte = data[0] if data else None
    last_byte = data[-1] if data else None
    checksum = hashlib.sha256(data).hexdigest()
    return JSONResponse(
        {"first_byte": first_byte, "last_byte": last_byte, "checksum": checksum}
    )

accelerate(app)
