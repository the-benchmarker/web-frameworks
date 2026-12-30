"""Serve the six v2 benchmark routes with TurboGears."""
import logging, sys

logging.disable(logging.CRITICAL)

from tg import expose, AppConfig, TGController, request, response
from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_multipart_file, parse_serialization_query, validate_boundary,
    validate_deserialization, validate_user_id,
)


class RootController(TGController):

    @expose(allowed_methods=["GET"])
    def index(self):
        return ""

    @expose()
    def user(self, id=None):
        if request.method == "POST":
            # POST /user
            return ""
        # GET /user/{id}
        result = validate_user_id(id or "")
        if result is None:
            response.status_code = 400
            return ""
        response.content_type = "application/json"
        return json_dumps(result).decode()

    @expose(allowed_methods=["GET"])
    def serialization(self):
        result = parse_serialization_query(request.GET)
        if result is None:
            response.status_code = 400
            return ""
        response.content_type = "application/json"
        return json_dumps(result).decode()

    @expose(allowed_methods=["POST"])
    def deserialization(self):
        ct = request.headers.get("Content-Type", "")
        if not is_json_media_type(media_type(ct)):
            response.status_code = 415
            return ""
        if request.GET:
            response.status_code = 400
            return ""
        body = request.body
        result = validate_deserialization(body)
        if result is None:
            response.status_code = 400
            return ""
        response.content_type = "application/json"
        return json_dumps(result).decode()

    @expose(allowed_methods=["POST"])
    def upload(self):
        ct = request.headers.get("Content-Type", "")
        if not is_multipart_form_data(media_type(ct)):
            response.status_code = 415
            return ""
        boundary = validate_boundary(ct)
        if boundary is None:
            response.status_code = 400
            return ""
        body = request.body
        data = parse_multipart_file(body, boundary)
        if data is None:
            response.status_code = 400
            return ""
        response.content_type = "application/json"
        return json_dumps(compute_upload(data)).decode()


config = AppConfig(minimal=True, root_controller=RootController())
app = config.make_wsgi_app()
