"""the-benchmarker/web-frameworks server for mq-bridge (Python).

Implements the v2 scenario (SCENARIO.md) on ``0.0.0.0:3000``:

======  ========================  ===========================================
Method  Path                      Response
======  ========================  ===========================================
GET     ``/``                     200, empty body
GET     ``/user/:id``             ``{"id":"00000042"}``
POST    ``/user``                 200, empty body
GET     ``/serialization?seed=``  array of 100 ``{"seed":"abcdefgh"}``
POST    ``/deserialization``      ``{"count":100,"checksum":4950}``
POST    ``/upload``               first byte, last byte and SHA-256 of a file
======  ========================  ===========================================

mq-bridge handles HTTP in Rust on its inline-response fast path and calls
``handle`` for every request. A process runs Python on one core at a time, so
there is one process per CPU; they share the port through ``SO_REUSEPORT``.
"""

import logging
import os
import re
import signal
from hashlib import sha256
from multiprocessing import Process
from multiprocessing.connection import wait
from urllib.parse import parse_qsl, unquote

from mq_bridge import Message, Route
from python_multipart import MultipartParser
from python_multipart.exceptions import MultipartParseError
from python_multipart.multipart import parse_options_header

CONFIG = {
    "input": {
        "http": {
            "url": os.environ.get("MQB_LISTEN", "0.0.0.0:3000"),
            # Accept loops per process. With 1 the port is bound without SO_REUSEPORT.
            "workers": 2,
            "concurrency_limit": 65536,
            "inline_response_fast_path": True,
            "server_protocol": "http1_only",
            # The only request header the handlers read; no other becomes metadata.
            "forward_headers": ["content-type"],
        }
    },
    "output": {
        "response": {},
        # Otherwise every reply carries a generated `correlation_id` header.
        "middlewares": [{"metadata": {"remove": ["correlation_id"]}}],
    },
}

USER_PREFIX = "/user/"
JSON_TYPES = {"application/json", "text/x-json", "application/jsonrequest"}
ITEM_COUNT = 100
MAX_ID = 1_000_000

is_user_id = re.compile(r"[0-9]{8}").fullmatch
is_seed = re.compile(r"[a-z]{8}").fullmatch

class HttpError(Exception):
    def __init__(self, status: int) -> None:
        self.status = status

def json_reply(data) -> Message:
    return Message.from_json(data, {"content-type": "application/json"})

def user(raw_id: str) -> Message:
    user_id = unquote(raw_id)
    if not is_user_id(user_id):
        raise HttpError(400)
    return json_reply({"id": user_id})

def serialization(query: str) -> Message:
    params = parse_qsl(query, keep_blank_values=True)
    if len(params) != 1 or params[0][0] != "seed" or not is_seed(params[0][1]):
        raise HttpError(400)
    # One dict, listed 100 times: it serializes the same as 100 copies.
    return json_reply([{"seed": params[0][1]}] * ITEM_COUNT)

def is_item_id(value) -> bool:
    # `type` rather than `isinstance`, because `bool` is an `int`.
    integral = type(value) is int or (type(value) is float and value.is_integer())
    return integral and 0 <= value <= MAX_ID

def deserialization(message: Message, content_type: str, query: str) -> Message:
    media_type = content_type.partition(";")[0].strip().lower()
    if media_type not in JSON_TYPES and not media_type.endswith("+json"):
        raise HttpError(415)
    if query:
        raise HttpError(400)
    try:
        ids = [item["id"] for item in message.json()["items"]]
    except (ValueError, TypeError, KeyError):
        raise HttpError(400) from None
    if len(ids) != ITEM_COUNT or not all(map(is_item_id, ids)):
        raise HttpError(400)
    return json_reply({"count": len(ids), "checksum": int(sum(ids))})

def uploaded_files(body: bytes, boundary: bytes) -> list[bytes]:
    """The contents of all files uploaded as ``file``."""
    files: list[bytes] = []
    headers: dict[bytes, bytes] = {}
    chunks: list[bytes] = []
    header = b""
    complete = False

    # The body is parsed in one go, so every header arrives in one piece.
    def on_header_field(data: bytes, start: int, end: int) -> None:
        nonlocal header
        header = data[start:end].lower()

    def on_header_value(data: bytes, start: int, end: int) -> None:
        headers[header] = data[start:end]

    def on_part_data(data: bytes, start: int, end: int) -> None:
        chunks.append(data[start:end])

    def on_part_end() -> None:
        options = parse_options_header(headers.get(b"content-disposition"))[1]
        filename = options.get(b"filename")
        # An empty filename is a file input without a selected file.
        if options.get(b"name") == b"file" and filename != b"":
            if filename is None:
                raise HttpError(400)
            files.append(b"".join(chunks))
        headers.clear()
        chunks.clear()

    def on_end() -> None:
        nonlocal complete
        complete = True

    callbacks = {
        "on_header_field": on_header_field,
        "on_header_value": on_header_value,
        "on_part_data": on_part_data,
        "on_part_end": on_part_end,
        "on_end": on_end,
    }
    try:
        MultipartParser(boundary, callbacks).write(body)
    except MultipartParseError:
        raise HttpError(400) from None
    if not complete:
        raise HttpError(400)
    return files

def upload(message: Message, content_type: str) -> Message:
    media_type, options = parse_options_header(content_type)
    if media_type != b"multipart/form-data":
        raise HttpError(415)
    boundary = options.get(b"boundary")
    # RFC 2046 bchars: 1-70 characters, not ending in a space; '@' and other
    # invalid characters must be rejected with 400.
    if (
        not boundary
        or not re.fullmatch(rb"[0-9A-Za-z'()+_,./:=? -]{1,70}", boundary)
        or boundary.endswith(b" ")
    ):
        raise HttpError(400)
    files = uploaded_files(message.payload, boundary)
    if len(files) != 1:
        raise HttpError(400)
    data = files[0]
    return json_reply(
        {
            "first_byte": data[0] if data else None,
            "last_byte": data[-1] if data else None,
            "checksum": sha256(data).hexdigest(),
        }
    )

def dispatch(message: Message) -> Message:
    metadata = message.metadata
    method = metadata["http_method"]
    path = metadata["http_path"]

    if method == "GET":
        if path == "/":
            return Message(b"")
        if path.startswith(USER_PREFIX):
            return user(path.removeprefix(USER_PREFIX))
        if path == "/serialization":
            return serialization(metadata.get("http_query", ""))
    elif method == "POST":
        if path == "/user":
            return Message(b"")
        content_type = metadata.get("content-type", "")
        if path == "/deserialization":
            return deserialization(
                message, content_type, metadata.get("http_query", "")
            )
        if path == "/upload":
            return upload(message, content_type)
    raise HttpError(404)

def handle(message: Message) -> Message:
    try:
        return dispatch(message)
    except HttpError as error:
        return Message(b"", {"http_status_code": str(error.status)})

def serve() -> None:
    # The suite requires logging to be off; the parser warns about malformed bodies.
    logging.disable()
    Route.from_config(CONFIG, "the-benchmarker").with_handler(handle).run()

def main() -> None:
    # On exit, multiprocessing terminates the daemon workers.
    signal.signal(signal.SIGTERM, lambda *_: sys.exit())
    count = int(os.environ.get("MQB_WORKERS", 0)) or os.process_cpu_count() or 1
    workers = [Process(target=serve, daemon=True) for _ in range(count)]
    for worker in workers:
        worker.start()
    # If one worker stops, stop the rest too instead of serving with fewer.
    wait([worker.sentinel for worker in workers])
    sys.exit("A worker stopped")

if __name__ == "__main__":
    main()
