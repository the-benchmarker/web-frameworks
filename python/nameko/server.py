"""Serve the six v2 benchmark routes with Nameko."""
import logging, sys

logging.disable(logging.CRITICAL)

from nameko.web.handlers import http
from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_multipart_file, parse_serialization_query, validate_boundary,
    validate_deserialization, validate_user_id,
)

JSON_HEADERS = {"Content-Type": "application/json"}


class WebServer:
    name = "web_server"

    @http("GET", "/")
    def index(self, request):
        return 200, ""

    @http("GET", "/user/<user_id>")
    def get_user(self, request, user_id):
        result = validate_user_id(user_id)
        if result is None:
            return 400, ""
        return 200, JSON_HEADERS, json_dumps(result).decode()

    @http("POST", "/user")
    def create_user(self, request):
        return 200, ""

    @http("GET", "/serialization")
    def serialization(self, request):
        result = parse_serialization_query(request.args)
        if result is None:
            return 400, ""
        return 200, JSON_HEADERS, json_dumps(result).decode()

    @http("POST", "/deserialization")
    def deserialization(self, request):
        ct = request.headers.get("Content-Type", "")
        if not is_json_media_type(media_type(ct)):
            return 415, ""
        if request.args:
            return 400, ""
        body = request.get_data()
        result = validate_deserialization(body)
        if result is None:
            return 400, ""
        return 200, JSON_HEADERS, json_dumps(result).decode()

    @http("POST", "/upload")
    def upload(self, request):
        ct = request.headers.get("Content-Type", "")
        if not is_multipart_form_data(media_type(ct)):
            return 415, ""
        boundary = validate_boundary(ct)
        if boundary is None:
            return 400, ""
        body = request.get_data()
        data = parse_multipart_file(body, boundary)
        if data is None:
            return 400, ""
        return 200, JSON_HEADERS, json_dumps(compute_upload(data)).decode()
