"""Serve the six v2 benchmark routes with Robyn.

Robyn parses CLI arguments (--workers, --processes, --log-level) through its
Config class when Robyn(__file__) is instantiated. The Dockerfile entry point
is `python server.py --workers=N --processes=N --log-level=CRITICAL`, so the
app must be created at module level (to trigger arg parsing) and started
inside the __main__ guard.
"""
import logging
import urllib.parse

logging.disable(logging.CRITICAL)

from robyn import Robyn, Request, Response
from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_multipart_file, serialization_response, validate_boundary,
    validate_deserialization, validate_user_id,
)

# Instantiating Robyn triggers Config() which parses sys.argv for
# --workers, --processes, --log-level, etc.
app = Robyn(__file__)


def _json_response(data: object, status: int = 200) -> Response:
    return Response(
        status_code=status,
        description=json_dumps(data).decode(),
        headers={"Content-Type": "application/json"},
    )


def _empty_response(status: int = 200) -> Response:
    return Response(status_code=status, description="", headers={})


def _get_header(request: Request, name: str) -> str:
    """Read a header value; Robyn Headers.get() takes no default and
    header name casing may vary."""
    headers = request.headers
    for key in (name, name.lower(), name.upper()):
        try:
            val = headers.get(key)
            if val:
                return val
        except Exception:
            pass
    try:
        return headers.to_dict().get(name.lower(), "")
    except Exception:
        return ""


@app.get("/")
async def index(request: Request) -> Response:
    return _empty_response()


@app.get("/user/:id")
async def get_user(request: Request) -> Response:
    # Robyn does not percent-decode path parameters; decode manually.
    raw_id = request.path_params.get("id", "")
    user_id = urllib.parse.unquote(raw_id)
    result = validate_user_id(user_id)
    if result is None:
        return _empty_response(400)
    return _json_response(result)


@app.post("/user")
async def create_user(request: Request) -> Response:
    return _empty_response()


@app.get("/serialization")
async def serialization(request: Request) -> Response:
    qp = request.query_params
    # QueryParams.to_dict() returns dict[str, list[str]].
    # Count total values across all keys for the exactly-one-param check.
    try:
        d = qp.to_dict()
    except Exception:
        d = {}
    total = sum(len(v) for v in d.values()) if d else 0
    seed = None
    if total == 1 and "seed" in d and len(d["seed"]) == 1:
        seed = d["seed"][0]
    result = serialization_response(seed, total)
    if result is None:
        return _empty_response(400)
    return _json_response(result)


@app.post("/deserialization")
async def deserialization(request: Request) -> Response:
    mt = media_type(_get_header(request, "Content-Type"))
    if not is_json_media_type(mt):
        return _empty_response(415)
    # Check for query params via to_dict() since QueryParams may not
    # support direct truthiness testing.
    try:
        if request.query_params.to_dict():
            return _empty_response(400)
    except Exception:
        pass
    body = request.body
    if isinstance(body, str):
        body = body.encode()
    result = validate_deserialization(body)
    if result is None:
        return _empty_response(400)
    return _json_response(result)


@app.post("/upload")
async def upload(request: Request) -> Response:
    ct = _get_header(request, "Content-Type")
    if not is_multipart_form_data(media_type(ct)):
        return _empty_response(415)
    if validate_boundary(ct) is None:
        return _empty_response(400)
    # Robyn consumes the multipart body during parsing. request.body contains
    # the concatenated field data. Check form_data for the field name.
    body = request.body
    if isinstance(body, str):
        body = body.encode()
    if not body:
        return _empty_response(400)
    # Verify the file field is named "file" via form_data.
    try:
        form = request.form_data
        if form and "file" not in form:
            return _empty_response(400)
    except Exception:
        pass
    return _json_response(compute_upload(body))


if __name__ == "__main__":
    app.start(host="0.0.0.0", port=3000)
