"""Serve the six v2 benchmark routes with Jero."""
import logging, sys

logging.disable(logging.CRITICAL)

from jero import BaseApp, Endpoint, Struct, Request, Response
from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, parse_serialization_query, validate_boundary,
    validate_deserialization, validate_user_id,
)

class UserPath(Struct):
    id: str

class Index(Endpoint, path="/"):
    async def get(self) -> Response:
        return Response(content=b"", media_type="text/plain")

class GetUser(Endpoint, path="/user/{id}"):
    async def get(self, path: UserPath) -> Response:
        result = validate_user_id(path.id)
        if result is None:
            return Response(status_code=400)
        return Response(content=json_dumps(result), media_type="application/json")

class CreateUser(Endpoint, path="/user"):
    async def post(self) -> Response:
        return Response(content=b"", media_type="text/plain")

class Serialization(Endpoint, path="/serialization"):
    async def get(self, request: Request) -> Response:
        result = parse_serialization_query(request.query_params)
        if result is None:
            return Response(status_code=400)
        return Response(content=json_dumps(result), media_type="application/json")

class Deserialization(Endpoint, path="/deserialization"):
    async def post(self, request: Request) -> Response:
        mt = media_type(request.headers.get("Content-Type"))
        if not is_json_media_type(mt):
            return Response(status_code=415)
        if request.query_params:
            return Response(status_code=400)
        result = validate_deserialization(await request.body())
        if result is None:
            return Response(status_code=400)
        return Response(content=json_dumps(result), media_type="application/json")

class Upload(Endpoint, path="/upload"):
    async def post(self, request: Request) -> Response:
        ct = request.headers.get("Content-Type", "")
        if not is_multipart_form_data(media_type(ct)):
            return Response(status_code=415)
        if validate_boundary(ct) is None:
            return Response(status_code=400)
        form = await request.form()
        f = form.get("file") if form else None
        if not f or not getattr(f, "filename", None):
            return Response(status_code=400)
        data = await f.read()
        return Response(content=json_dumps(compute_upload(data)), media_type="application/json")

class App(BaseApp):
    async def wire(self) -> None:
        self._include_endpoint(Index())
        self._include_endpoint(GetUser())
        self._include_endpoint(CreateUser())
        self._include_endpoint(Serialization())
        self._include_endpoint(Deserialization())
        self._include_endpoint(Upload())

app = App()
