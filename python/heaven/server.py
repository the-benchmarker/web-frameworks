"""Serve the six v2 benchmark routes with Heaven.

Heaven API notes (v2.4):
  - req.params    -> path parameters (dict)
  - req.queries   -> query string parameters (dict, parse_qs style)
  - req.headers   -> HTTP headers (dict, lowercase string keys)
  - req.body      -> raw body bytes (property, not a coroutine)
  - req.form      -> Form object; `await req.form` is safe on buffered routes
  - res.status    -> integer status code
  - res.headers   -> set via (key, value) tuple: res.headers = ("X-Key", "val")
                     or via method: res.header("X-Key", "val")
  - res.body      -> str or bytes response body
"""
import logging

logging.disable(logging.CRITICAL)

from heaven import Router
from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, serialization_response, validate_boundary,
    validate_deserialization, validate_user_id,
)


def _set_json(res):
    """Set Content-Type: application/json on a Heaven response."""
    res.header("Content-Type", "application/json")


async def empty(req, res, ctx):
    res.body = ""


async def get_user(req, res, ctx):
    result = validate_user_id(req.params.get("id", ""))
    if result is None:
        res.status = 400
        res.body = ""
        return
    _set_json(res)
    res.body = json_dumps(result).decode()


async def serialization(req, res, ctx):
    queries = req.queries
    seed = queries.get("seed")
    result = serialization_response(seed, len(queries))
    if result is None:
        res.status = 400
        res.body = ""
        return
    _set_json(res)
    res.body = json_dumps(result).decode()


async def deserialization(req, res, ctx):
    mt = media_type(req.headers.get("content-type", ""))
    if not is_json_media_type(mt):
        res.status = 415
        res.body = ""
        return
    if req.queries:
        res.status = 400
        res.body = ""
        return
    result = validate_deserialization(req.body)
    if result is None:
        res.status = 400
        res.body = ""
        return
    _set_json(res)
    res.body = json_dumps(result).decode()


async def upload(req, res, ctx):
    ct = req.headers.get("content-type", "")
    if not is_multipart_form_data(media_type(ct)):
        res.status = 415
        res.body = ""
        return
    if validate_boundary(ct) is None:
        res.status = 400
        res.body = ""
        return
    # Heaven parses multipart natively via req.form; malformed bodies raise,
    # which the contract maps to 400 rather than a 500.
    try:
        form = await req.form
    except Exception:
        res.status = 400
        res.body = ""
        return
    f = form.get("file") if form else None
    # File uploads are heaven.form.File objects; plain fields are strings.
    if f is None or not hasattr(f, "filename") or not f.filename:
        res.status = 400
        res.body = ""
        return
    _set_json(res)
    res.body = json_dumps(compute_upload(f.content)).decode()


app = Router()
app.GET("/", empty)
app.GET("/user/:id", get_user)
app.POST("/user", empty)
app.GET("/serialization", serialization)
app.POST("/deserialization", deserialization)
app.POST("/upload", upload)
