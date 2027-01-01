"""Serve the six v2 benchmark routes with Flask.

All validation and business logic lives in the shared ``v2`` module
(symlinked from ``python/.libs/benchmark.py``). This file only wires Flask's
routing to the shared validators.
"""

import logging

from flask import Flask, Response, request

from benchmark import (
    compute_upload,
    is_json_media_type,
    is_multipart_form_data,
    json_dumps,
    media_type,
    parse_serialization_query,
    validate_boundary,
    validate_deserialization,
    validate_user_id,
)

# Disable access and error logs.
logging.disable(logging.CRITICAL)

app = Flask(__name__)

def _json(data: object, status: int = 200) -> Response:
    """Build a compact JSON response."""
    return Response(json_dumps(data), status=status, content_type="application/json")

@app.get("/")
def index() -> Response:
    """Route 1: Static routing — empty 200."""
    return Response()

@app.get("/user/<user_id>")
def user_info(user_id: str) -> Response:
    """Route 2: Dynamic routing — validate 8-digit ID, return as JSON."""
    result = validate_user_id(user_id)
    if result is None:
        return Response(status=400)
    return _json(result)

@app.post("/user")
def user() -> Response:
    """Route 3: Method dispatch — empty 200 for POST /user."""
    return Response()

@app.get("/serialization")
def serialization() -> Response:
    """Route 4: JSON serialization — 100 objects with the validated seed."""
    result = parse_serialization_query(request.args)
    if result is None:
        return Response(status=400)
    return _json(result)

@app.post("/deserialization")
def deserialization() -> Response:
    """Route 5: JSON deserialization — validate items, return count+checksum."""
    mt = media_type(request.headers.get("Content-Type"))
    if not is_json_media_type(mt):
        return Response(status=415)
    if request.args:
        return Response(status=400)
    result = validate_deserialization(request.get_data())
    if result is None:
        return Response(status=400)
    return _json(result)

@app.post("/upload")
def upload() -> Response:
    """Route 6: Multipart upload — hash the file, return edge bytes + SHA-256."""
    ct = request.headers.get("Content-Type", "")
    if not is_multipart_form_data(media_type(ct)):
        return Response(status=415)
    if validate_boundary(ct) is None:
        return Response(status=400)

    files = request.files.getlist("file")
    # A text field named "file" cannot supply the file.
    if "file" in request.form:
        return Response(status=400)
    # Filter out unselected file inputs (empty filename).
    selected = [f for f in files if f.filename]
    if len(selected) != 1:
        return Response(status=400)

    return _json(compute_upload(selected[0].read()))

if __name__ == "__main__":
    app.run(host="0.0.0.0", port=3000, debug=False)
