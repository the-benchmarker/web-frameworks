"""Serve the six v2 benchmark routes with Nameko."""
import logging, sys

logging.disable(logging.CRITICAL)

from nameko.web.handlers import http
from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_serialization_query, validate_boundary,
    validate_deserialization, validate_user_id,
)

class WebServer:
    @http("GET", "/")
    def index(self, request):
        return ""

    @http("GET", "/user/<user_id>")
    def get_user(self, request, user_id):
        result = validate_user_id(user_id)
        if result is None:
            return 400, ""
        return 200, json_dumps(result).decode()

    @http("POST", "/user")
    def create_user(self, request):
        return ""

    @http("GET", "/serialization")
    def serialization(self, request):
        result = parse_serialization_query(request.args)
        if result is None:
            return 400, ""
        return 200, json_dumps(result).decode()
