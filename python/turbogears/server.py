"""Serve the six v2 benchmark routes with TurboGears."""
import logging, sys

logging.disable(logging.CRITICAL)

from tg import expose, AppConfig, TGController, response
from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_serialization_query, validate_boundary,
    validate_deserialization, validate_user_id,
)

class RootController(TGController):
    @expose()
    def index(self):
        return ""

    @expose()
    def user(self, id=None):
        if id is None:
            return ""
        result = validate_user_id(id)
        if result is None:
            response.status = 400
            return ""
        response.content_type = "application/json"
        return json_dumps(result).decode()

config = AppConfig(minimal=True, root_controller=RootController())
app = config.make_wsgi_app()
