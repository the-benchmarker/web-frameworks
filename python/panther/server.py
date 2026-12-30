"""Serve the six v2 benchmark routes with Panther."""
import logging, sys

logging.disable(logging.CRITICAL)

from panther import Panther
from panther.app import API
from panther.request import Request
from panther.response import Response, PlainTextResponse
from panther.status import HTTP_200_OK, HTTP_400_BAD_REQUEST, HTTP_415_UNSUPPORTED_MEDIA_TYPE
from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data,
    media_type, parse_multipart_file, parse_serialization_query, validate_boundary,
    validate_deserialization, validate_user_id,
)


def _json_response(data, status_code=HTTP_200_OK):
    return Response(data, status_code=status_code, headers={"Content-Type": "application/json"})


@API(methods=["GET"])
async def index(request: Request):
    return PlainTextResponse("", status_code=HTTP_200_OK)


@API(methods=["GET"])
async def get_user(request: Request, id: str):
    result = validate_user_id(id)
    if result is None:
        return PlainTextResponse("", status_code=HTTP_400_BAD_REQUEST)
    return _json_response(result)


@API(methods=["POST"])
async def create_user(request: Request):
    return PlainTextResponse("", status_code=HTTP_200_OK)


@API(methods=["GET"])
async def serialization(request: Request):
    result = parse_serialization_query(request.query_params)
    if result is None:
        return PlainTextResponse("", status_code=HTTP_400_BAD_REQUEST)
    return _json_response(result)


@API(methods=["POST"])
async def deserialization(request: Request):
    ct = request.headers["content-type"] or ""
    if not is_json_media_type(media_type(ct)):
        return PlainTextResponse("", status_code=HTTP_415_UNSUPPORTED_MEDIA_TYPE)
    if request.query_params:
        return PlainTextResponse("", status_code=HTTP_400_BAD_REQUEST)
    body = await request.read_body()
    result = validate_deserialization(body)
    if result is None:
        return PlainTextResponse("", status_code=HTTP_400_BAD_REQUEST)
    return _json_response(result)


@API(methods=["POST"])
async def upload(request: Request):
    ct = request.headers["content-type"] or ""
    if not is_multipart_form_data(media_type(ct)):
        return PlainTextResponse("", status_code=HTTP_415_UNSUPPORTED_MEDIA_TYPE)
    boundary = validate_boundary(ct)
    if boundary is None:
        return PlainTextResponse("", status_code=HTTP_400_BAD_REQUEST)
    body = await request.read_body()
    data = parse_multipart_file(body, boundary)
    if data is None:
        return PlainTextResponse("", status_code=HTTP_400_BAD_REQUEST)
    return _json_response(compute_upload(data))


url_routing = {
    "": index,
    "user/<id>": get_user,
    "user": create_user,
    "serialization": serialization,
    "deserialization": deserialization,
    "upload": upload,
}

app = Panther(__name__, configs=__name__, urls=url_routing)
