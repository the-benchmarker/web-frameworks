"""Serve the six v2 benchmark routes with TurboGears2."""
import logging
import re
from urllib.parse import parse_qsl

logging.disable(logging.CRITICAL)

from tg import expose, request, response, AppConfig, TGController
from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_multipart_file, validate_boundary,
    validate_deserialization, validate_user_id,
)

ITEM_COUNT = 100


class RootController(TGController):
    @expose()
    def index(self):
        return ""

    @expose()
    def user(self, id=None):
        if request.method == "POST":
            return ""
        if id is None:
            response.status = 404
            return ""
        result = validate_user_id(id)
        if result is None:
            response.status = 400
            return ""
        response.content_type = "application/json"
        return json_dumps(result).decode()

    @expose()
    def serialization(self):
        raw_qs = request.environ.get("QUERY_STRING", "")
        pairs = parse_qsl(raw_qs, keep_blank_values=True)
        if len(pairs) != 1 or pairs[0][0] != "seed":
            response.status = 400
            return ""
        seed = pairs[0][1]
        if not re.fullmatch("[a-z]{8}", seed):
            response.status = 400
            return ""
        response.content_type = "application/json"
        return json_dumps([{"seed": seed} for _ in range(ITEM_COUNT)]).decode()

    @expose()
    def deserialization(self):
        if request.method != "POST":
            response.status = 404
            return ""
        mt = media_type(request.headers.get("Content-Type", ""))
        if not is_json_media_type(mt):
            response.status = 415
            return ""
        if request.environ.get("QUERY_STRING"):
            response.status = 400
            return ""
        body = request.body
        result = validate_deserialization(body)
        if result is None:
            response.status = 400
            return ""
        response.content_type = "application/json"
        return json_dumps(result).decode()

    @expose()
    def upload(self):
        if request.method != "POST":
            response.status = 404
            return ""
        ct = request.headers.get("Content-Type", "")
        if not is_multipart_form_data(media_type(ct)):
            response.status = 415
            return ""
        boundary = validate_boundary(ct)
        if boundary is None:
            response.status = 400
            return ""
        body = request.body
        data = parse_multipart_file(body, boundary)
        if data is None:
            response.status = 400
            return ""
        response.content_type = "application/json"
        return json_dumps(compute_upload(data)).decode()


config = AppConfig(minimal=True, root_controller=RootController())
app = config.make_wsgi_app()
