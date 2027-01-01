"""Serve the six v2 benchmark routes with Bottle."""
import io
import logging

logging.disable(logging.CRITICAL)

from bottle import Bottle, request, response

from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, serialization_response, validate_boundary,
    validate_deserialization, validate_user_id,
)

app = Bottle()


@app.hook("before_request")
def _normalize_chunked_body() -> None:
    """Present a dechunked body the way bottle's own parsers expect.

    Cheroot decodes chunked request bodies and sets wsgi.input_terminated,
    but still passes the Transfer-Encoding header through. Bottle sees the
    header and tries to decode the already-decoded stream again, which fails.
    Replace the stream with the decoded body and drop the header so bottle's
    body, form, and file parsers see a plain Content-Length request.
    """
    env = request.environ
    if not env.get("wsgi.input_terminated"):
        return
    if "chunked" not in env.get("HTTP_TRANSFER_ENCODING", "").lower():
        return
    body = env["wsgi.input"].read()
    env["wsgi.input"] = io.BytesIO(body)
    env["CONTENT_LENGTH"] = str(len(body))
    env.pop("HTTP_TRANSFER_ENCODING", None)

def _json(data: object, status: int = 200) -> str:
    response.status = status
    response.content_type = "application/json"
    return json_dumps(data).decode()

@app.get("/")
def index() -> str:
    return ""

@app.get("/user/<user_id>")
def user_info(user_id: str) -> str:
    result = validate_user_id(user_id)
    if result is None:
        response.status = 400
        return ""
    return _json(result)

@app.post("/user")
def user() -> str:
    return ""

@app.get("/serialization")
def serialization() -> str:
    seed = request.query.get("seed")
    count = len(request.query)
    result = serialization_response(seed, count)
    if result is None:
        response.status = 400
        return ""
    return _json(result)

@app.post("/deserialization")
def deserialization() -> str:
    mt = media_type(request.headers.get("Content-Type"))
    if not is_json_media_type(mt):
        response.status = 415
        return ""
    if request.query:
        response.status = 400
        return ""
    result = validate_deserialization(request.body.read())
    if result is None:
        response.status = 400
        return ""
    return _json(result)

@app.post("/upload")
def upload() -> str:
    ct = request.headers.get("Content-Type", "")
    if not is_multipart_form_data(media_type(ct)):
        response.status = 415
        return ""
    if validate_boundary(ct) is None:
        response.status = 400
        return ""
    f = request.files.get("file")
    if not f or not f.filename or request.forms.get("file"):
        response.status = 400
        return ""
    return _json(compute_upload(f.file.read()))

if __name__ == "__main__":
    import sys
    options = {
        "quiet": True,
        "host": "0.0.0.0",
        "port": int(sys.argv[1]) if len(sys.argv) > 1 else 3000,
    }
    if len(sys.argv) > 2:
        options["server"] = sys.argv[2]
    app.run(**options)
