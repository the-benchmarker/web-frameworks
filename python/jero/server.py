"""Serve the six v2 benchmark routes with Jero."""
import logging
from contextvars import ContextVar
from urllib.parse import parse_qsl, unquote

logging.disable(logging.CRITICAL)

from jero import (
    BaseApp,
    BytesResponse,
    Endpoint,
    HTTPError,
    RawHeaders,
    Struct,
    UnsupportedMediaTypeError,
)

from benchmark import (
    build_serialization,
    compute_upload,
    is_json_media_type,
    is_multipart_form_data,
    json_dumps,
    media_type,
    parse_multipart_file,
    validate_boundary,
    validate_deserialization,
    validate_seed,
    validate_user_id,
)

# The raw query string of the request currently being served. Jero's typed
# ``params`` binding parses the query string into a last-wins dict that skips
# pairs with a blank or missing value, so a handler cannot see ``other=`` or
# ``other`` — yet the benchmark contract rejects any extra query parameter,
# blank value included. The app records the raw string from the ASGI scope on
# every request so the handlers below can check what the binder hides. The
# seed value itself still comes from the framework's ``params`` binding, so a
# repeated ``seed`` keeps the framework's last-wins handling.
_query_string: ContextVar[bytes] = ContextVar("benchmark_query_string", default=b"")


class BadRequest(HTTPError, type="bad-request", title="Bad Request", status=400):
    """The request does not satisfy the benchmark contract."""


def _json_response(payload: object) -> BytesResponse:
    return BytesResponse(
        content=json_dumps(payload),
        raw_headers={"content-type": "application/json"},
    )


def _query_pairs() -> list[tuple[str, str]]:
    """Every query pair of the current request, blank values included."""
    raw = _query_string.get()
    if not raw:
        return []
    return parse_qsl(raw.decode("latin-1"), keep_blank_values=True)


class UserPath(Struct):
    id: str


class SeedQuery(Struct, forbid_unknown_fields=True):
    seed: str


class Index(Endpoint, path="/"):
    async def get(self) -> BytesResponse:
        return BytesResponse(content=b"")


class GetUser(Endpoint, path="/user/{id}"):
    async def get(self, path: UserPath) -> BytesResponse:
        # Jero does not percent-decode path parameters; decode here.
        result = validate_user_id(unquote(path.id))
        if result is None:
            raise BadRequest()
        return _json_response(result)


class CreateUser(Endpoint, path="/user"):
    async def post(self) -> BytesResponse:
        return BytesResponse(content=b"")


class Serialization(Endpoint, path="/serialization"):
    async def get(self, params: SeedQuery) -> BytesResponse:
        # The binder already rejected a missing seed and any extra parameter
        # with a value; reject the blank/valueless extras it cannot see.
        for key, _ in _query_pairs():
            if key != "seed":
                raise BadRequest()
        seed = validate_seed(params.seed)
        if seed is None:
            raise BadRequest()
        return _json_response(build_serialization(seed))


class Deserialization(Endpoint, path="/deserialization"):
    async def post(self, content: bytes, raw_headers: RawHeaders) -> BytesResponse:
        ct = raw_headers.get("content-type")
        if not is_json_media_type(media_type(ct)):
            raise UnsupportedMediaTypeError()
        if _query_pairs():
            raise BadRequest()
        result = validate_deserialization(content)
        if result is None:
            raise BadRequest()
        return _json_response(result)


class Upload(Endpoint, path="/upload"):
    async def post(self, content: bytes, raw_headers: RawHeaders) -> BytesResponse:
        ct = raw_headers.get("content-type") or ""
        if not is_multipart_form_data(media_type(ct)):
            raise UnsupportedMediaTypeError()
        boundary = validate_boundary(ct)
        if boundary is None:
            raise BadRequest()
        file_data = parse_multipart_file(content, boundary)
        if file_data is None:
            raise BadRequest()
        return _json_response(compute_upload(file_data))


class App(BaseApp):
    async def wire(self) -> None:
        self._include_endpoint(Index())
        self._include_endpoint(GetUser())
        self._include_endpoint(CreateUser())
        self._include_endpoint(Serialization())
        self._include_endpoint(Deserialization())
        self._include_endpoint(Upload())

    async def __call__(self, scope, receive, send) -> None:
        if scope["type"] == "http":
            _query_string.set(scope.get("query_string", b""))
        await super().__call__(scope, receive, send)


app = App()
