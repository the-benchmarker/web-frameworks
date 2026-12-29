"""A UserController Module."""

from urllib.parse import parse_qsl

from masonite.controllers import Controller
from masonite.facades import Request

from app.benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data,
    media_type, parse_multipart_file, parse_serialization_query,
    validate_boundary, validate_deserialization, validate_user_id,
)


class UserController(Controller):
    """Serve the six v2 benchmark routes.

    The Request facade is used instead of constructor injection: the
    application runs with container argument remembering enabled, which
    would otherwise reuse the first request's object on later calls.
    Content-Type and the raw body are read from the WSGI environ because
    masonite's HeaderBag only loads HTTP_* keys and its InputBag eagerly
    consumes wsgi.input (see wsgi.py, which preserves the raw body).
    """

    def index(self):
        return ("", 200)

    def show(self):
        # Read the ID from the raw path: the route regex anchors with $,
        # which in Python also matches before a trailing newline, so the
        # captured parameter can drop bytes the client actually sent.
        path = Request.environ.get("PATH_INFO", "")
        user_id = path[len("/user/"):] if path.startswith("/user/") else ""
        result = validate_user_id(user_id)
        if result is None:
            return ("", 400)
        return (result, 200)

    def create(self):
        return ("", 200)

    def serialization(self):
        # Parse the raw query string: masonite's InputBag collapses
        # duplicate parameters, which the contract must reject.
        query = {}
        for key, value in parse_qsl(
            Request.environ.get("QUERY_STRING", ""), keep_blank_values=True
        ):
            query.setdefault(key, []).append(value)
        result = parse_serialization_query(query)
        if result is None:
            return ("", 400)
        return (result, 200)

    def deserialization(self):
        environ = Request.environ
        mt = media_type(environ.get("CONTENT_TYPE", ""))
        if not is_json_media_type(mt):
            return ("", 415)
        if environ.get("QUERY_STRING"):
            return ("", 400)
        result = validate_deserialization(environ.get("benchmark.raw_body", b""))
        if result is None:
            return ("", 400)
        return (result, 200)

    def upload(self):
        environ = Request.environ
        ct = environ.get("CONTENT_TYPE", "")
        if not is_multipart_form_data(media_type(ct)):
            return ("", 415)
        boundary = validate_boundary(ct)
        if boundary is None:
            return ("", 400)
        data = parse_multipart_file(environ.get("benchmark.raw_body", b""), boundary)
        if data is None:
            return ("", 400)
        return (compute_upload(data), 200)
