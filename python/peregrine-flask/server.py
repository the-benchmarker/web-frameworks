import hashlib
import json
import logging
import math
from urllib.parse import unquote_plus

from flask import Flask, Response, jsonify, request

logging.getLogger("werkzeug").disabled = True

app = Flask(__name__)
app.logger.disabled = True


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


@app.route("/", methods=["GET"])
def index():
    return Response(b"", status=200)


@app.route("/user/<id>", methods=["GET"])
def user_info(id: str):
    if not _is_eight_ascii_digits(id):
        return Response(b"", status=400)
    return jsonify({"id": id})


@app.route("/user", methods=["POST"])
def user():
    return Response(b"", status=200)


@app.route("/serialization", methods=["GET"])
def serialization():
    seed = _parse_seed_query(request.query_string)
    if seed is None:
        return Response(b"", status=400)
    return jsonify([{"seed": seed} for _ in range(100)])


@app.route("/deserialization", methods=["POST"])
def deserialization():
    if not _is_json_content_type(request.content_type):
        return Response(b"", status=415)
    if request.query_string:
        return Response(b"", status=400)
    checksum = _validate_deserialization(request.get_data(cache=False))
    if checksum is None:
        return Response(b"", status=400)
    return jsonify({"count": 100, "checksum": checksum})


@app.route("/upload", methods=["POST"])
def upload():
    status, boundary = _extract_multipart_boundary(request.content_type)
    if status != 200 or boundary is None:
        return Response(b"", status=status)
    files = []
    try:
        if request.form.getlist("file"):
            return Response(b"", status=400)
        files = request.files.getlist("file")
        selected = None
        for f in files:
            if not f.filename:
                continue
            if selected is not None:
                return Response(b"", status=400)
            selected = f
        if selected is None:
            return Response(b"", status=400)
        data = selected.read()
    except Exception:
        return Response(b"", status=400)
    finally:
        for f in files:
            try:
                f.close()
            except Exception:
                pass

    first_byte = data[0] if data else None
    last_byte = data[-1] if data else None
    checksum = hashlib.sha256(data).hexdigest()
    return jsonify(
        {"first_byte": first_byte, "last_byte": last_byte, "checksum": checksum}
    )
