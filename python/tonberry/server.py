"""Serve the six v2 benchmark routes with Tonberry."""
import logging
from urllib.parse import parse_qsl

logging.disable(logging.CRITICAL)

from tonberry import config, create_app, expose
from tonberry.exceptions import HTTPError, RouteNotFoundError
from tonberry.routers import DynamicRouter

from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_multipart_file, parse_serialization_query,
    validate_boundary, validate_deserialization, validate_user_id,
)

config.ACCESS_LOGGING = False
config.LOG_LEVEL = "CRITICAL"


class Root:
    """Routes served by Tonberry's class-tree router (``expose``).

    Tonberry matches one path segment per tree level, so the route string is
    the bare segment ("user", "index"); the remaining segments of
    /user/{id} are passed to the method as positional arguments.
    """

    @expose.get
    async def index(self):
        # GET /
        return ""

    @expose.get("user")
    async def get_user(self, user_id, **extra):
        # GET /user/{id}. **extra absorbs query parameters so they can
        # neither replace nor rescue the path ID.
        result = validate_user_id(user_id)
        if result is None:
            raise HTTPError(400)
        return result

    @expose.post("user")
    async def create_user(self, **extra):
        # POST /user
        return ""


class _QueryPairs:
    """Adapter exposing raw query pairs through multi_items()."""

    def __init__(self, pairs):
        self._pairs = pairs

    def multi_items(self):
        return list(self._pairs)


class PayloadRouter(DynamicRouter):
    """The three payload routes, validated against the raw request.

    Tonberry's MethodRouter merges query parameters and JSON request bodies
    into handler kwargs. That cannot express this contract: extra query
    parameters would raise RouteNotFoundError (404 instead of 400),
    malformed JSON bodies would crash the kwargs parsing (500 instead of
    400), and blank query values are dropped before the handler runs.
    These routes therefore read the raw query string and body themselves.
    """

    async def handle_request(self, request, response):
        if request.method == "GET" and request.path == "/serialization":
            return self._serialization(request, response)
        if request.method == "POST" and request.path == "/deserialization":
            return await self._deserialization(request, response)
        if request.method == "POST" and request.path == "/upload":
            return await self._upload(request, response)
        raise RouteNotFoundError

    @staticmethod
    def _respond(response, payload, status=200):
        response.status = status
        if payload is None:
            response.body = b""
        else:
            response.content_type = "application/json"
            response.body = json_dumps(payload)
        return response

    def _serialization(self, request, response):
        raw = request.raw_query_string or b""
        if isinstance(raw, bytes):
            raw = raw.decode("utf-8", errors="replace")
        # keep_blank_values=True: blank or extra parameters (e.g. "&other=")
        # must stay visible so they are rejected instead of ignored.
        pairs = parse_qsl(raw, keep_blank_values=True)
        result = parse_serialization_query(_QueryPairs(pairs))
        if result is None:
            return self._respond(response, None, 400)
        return self._respond(response, result)

    async def _deserialization(self, request, response):
        content_type = request.headers["content-type"] or ""
        if not is_json_media_type(media_type(content_type)):
            return self._respond(response, None, 415)
        if request.raw_query_string:
            return self._respond(response, None, 400)
        result = validate_deserialization(await request.get_body())
        if result is None:
            return self._respond(response, None, 400)
        return self._respond(response, result)

    async def _upload(self, request, response):
        content_type = request.headers["content-type"] or ""
        if not is_multipart_form_data(media_type(content_type)):
            return self._respond(response, None, 415)
        boundary = validate_boundary(content_type)
        if boundary is None:
            return self._respond(response, None, 400)
        data = parse_multipart_file(await request.get_body(), boundary)
        if data is None:
            return self._respond(response, None, 400)
        return self._respond(response, compute_upload(data))


app = create_app(root=Root)
app.add_router(PayloadRouter(app))
