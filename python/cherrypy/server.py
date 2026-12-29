"""Serve the six v2 benchmark routes with CherryPy.

CherryPy's default dispatcher passes query string parameters as keyword
arguments to exposed methods, so every handler accepts **kwargs and reads
the authoritative parameter set from cherrypy.request.params.
"""
import logging
import sys

logging.disable(logging.CRITICAL)

import cherrypy
from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_multipart_file, serialization_response,
    validate_boundary, validate_deserialization, validate_user_id,
)


def _json(data: object, status: int = 200) -> bytes:
    cherrypy.response.status = status
    cherrypy.response.headers["Content-Type"] = "application/json"
    return json_dumps(data)


class Root:
    @cherrypy.expose
    def index(self, **kwargs):
        if cherrypy.request.method != "GET":
            raise cherrypy.HTTPError(405)
        return b""

    @cherrypy.expose
    def user(self, user_id=None, **kwargs):
        method = cherrypy.request.method
        if method == "POST" and user_id is None:
            return b""
        if method == "GET" and user_id is not None:
            result = validate_user_id(user_id)
            if result is None:
                raise cherrypy.HTTPError(400)
            return _json(result)
        raise cherrypy.HTTPError(404)

    @cherrypy.expose
    def serialization(self, **kwargs):
        if cherrypy.request.method != "GET":
            raise cherrypy.HTTPError(405)
        # cherrypy.request.params merges query string and body params.
        # For a GET request it is exactly the query string parameters.
        params = cherrypy.request.params
        seed = params.get("seed")
        result = serialization_response(seed, len(params))
        if result is None:
            raise cherrypy.HTTPError(400)
        return _json(result)

    @cherrypy.expose
    def deserialization(self, **kwargs):
        if cherrypy.request.method != "POST":
            raise cherrypy.HTTPError(405)
        mt = media_type(cherrypy.request.headers.get("Content-Type") or "")
        if not is_json_media_type(mt):
            raise cherrypy.HTTPError(415)
        # Query string parameters arrive as kwargs; reject if any present.
        if kwargs:
            raise cherrypy.HTTPError(400)
        result = validate_deserialization(cherrypy.request.body.read())
        if result is None:
            raise cherrypy.HTTPError(400)
        return _json(result)

    @cherrypy.expose
    def upload(self, **kwargs):
        if cherrypy.request.method != "POST":
            raise cherrypy.HTTPError(405)
        ct = cherrypy.request.headers.get("Content-Type") or ""
        if not is_multipart_form_data(media_type(ct)):
            raise cherrypy.HTTPError(415)
        boundary = validate_boundary(ct)
        if boundary is None:
            raise cherrypy.HTTPError(400)
        # CherryPy parses multipart natively and passes fields as kwargs.
        # The file field arrives as a cherrypy._cpreqbody.Part object.
        file_field = kwargs.get("file")
        if file_field is None:
            raise cherrypy.HTTPError(400)
        # Handle both single file and list of files.
        files = file_field if isinstance(file_field, list) else [file_field]
        selected = [f for f in files if hasattr(f, "filename") and f.filename]
        if len(selected) != 1:
            raise cherrypy.HTTPError(400)
        return _json(compute_upload(selected[0].file.read()))


def _remap_upload_parse_error():
    """Map CherryPy multipart parser failures on /upload to contract statuses.

    CherryPy parses request bodies before the handler runs; its multipart
    parser raises ValueError/EOFError (surfacing as a 500) on malformed
    bodies, missing boundaries, and non-form-data multipart types, where
    the v2 contract requires 400/415. Intentional HTTPError statuses raised
    by the handlers never reach this hook.
    """
    exc = sys.exc_info()[1]
    if exc is None or exc.__traceback__ is None:
        return
    origin = None
    tb = exc.__traceback__
    while tb is not None:
        origin = tb.tb_frame.f_code.co_filename
        tb = tb.tb_next
    if not origin or not origin.endswith("_cpreqbody.py"):
        return
    request = cherrypy.request
    if request.method != "POST" or request.path_info != "/upload":
        return
    mt = media_type(request.headers.get("Content-Type") or "")
    if not mt.startswith("multipart/"):
        return
    code = 400 if is_multipart_form_data(mt) else 415

    def respond():
        response = cherrypy.serving.response
        response.status = code
        response.headers.pop("Content-Length", None)
        response.body = b""

    request.error_response = respond


cherrypy.tools.upload_parse_error_remap = cherrypy.Tool(
    "before_error_response", _remap_upload_parse_error
)

cherrypy.config.update({
    "environment": "production",
    "log.screen": False,
    "server.socket_host": "0.0.0.0",
    "server.socket_port": 3000,
    "tools.upload_parse_error_remap.on": True,
})
app = cherrypy.tree.mount(Root(), "")

if __name__ == "__main__":
    cherrypy.engine.start()
    cherrypy.engine.block()
