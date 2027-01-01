"""Serve the six v2 benchmark routes with Jero."""
import logging

logging.disable(logging.CRITICAL)

from jero import (
    BaseApp, Endpoint, Struct, BytesResponse, FilePart,
)
from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_serialization_query, validate_boundary,
    validate_deserialization, validate_user_id,
)


class UserPath(Struct):
    id: str


class SeedQuery(Struct, forbid_unknown_fields=True):
    seed: str | None = None


class NoQuery(Struct, forbid_unknown_fields=True):
    pass


class ContentTypeHeader(Struct):
    content_type: str | None = None


class UploadForm(Struct):
    file: FilePart | None = None


def _empty(status: int = 200) -> BytesResponse:
    return BytesResponse(content=b"", status_code=status)


def _json(data: object, status: int = 200) -> BytesResponse:
    return BytesResponse(
        content=json_dumps(data),
        status_code=status,
        raw_headers={"content-type": "application/json"},
    )


class Index(Endpoint, path="/"):
    async def get(self) -> bytes:
        return b""


class GetUser(Endpoint, path="/user/{id}"):
    async def get(self, path: UserPath) -> BytesResponse:
        result = validate_user_id(path.id)
        if result is None:
            return _empty(400)
        return _json(result)


class CreateUser(Endpoint, path="/user"):
    async def post(self) -> bytes:
        return b""


class Serialization(Endpoint, path="/serialization"):
    async def get(self, params: SeedQuery) -> BytesResponse:
        if params.seed is None:
            return _empty(400)
        result = parse_serialization_query({"seed": [params.seed]})
        if result is None:
            return _empty(400)
        return _json(result)


class Deserialization(Endpoint, path="/deserialization"):
    async def post(
        self,
        headers: ContentTypeHeader,
        params: NoQuery,
        content: bytes,
    ) -> BytesResponse:
        mt = media_type(headers.content_type or "")
        if not is_json_media_type(mt):
            return _empty(415)
        result = validate_deserialization(content)
        if result is None:
            return _empty(400)
        return _json(result)


class Upload(Endpoint, path="/upload"):
    async def post(
        self,
        headers: ContentTypeHeader,
        form: UploadForm,
    ) -> BytesResponse:
        ct = headers.content_type or ""
        if not is_multipart_form_data(media_type(ct)):
            return _empty(415)
        if validate_boundary(ct) is None:
            return _empty(400)
        f = form.file
        if f is None or not f.filename:
            return _empty(400)
        return _json(compute_upload(f.data))


class App(BaseApp):
    async def wire(self) -> None:
        self._include_endpoint(Index())
        self._include_endpoint(GetUser())
        self._include_endpoint(CreateUser())
        self._include_endpoint(Serialization())
        self._include_endpoint(Deserialization())
        self._include_endpoint(Upload())


app = App()
