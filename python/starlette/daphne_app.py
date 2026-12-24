"""Configure Daphne to pass multipart bodies to Starlette."""

from functools import partial

from daphne import http_protocol
from server import app

__all__ = ["app"]

# Let Starlette parse forms once. Twisted's default POST parser rejects valid
# quoted boundaries containing a colon before the request reaches ASGI.
http_protocol.WebRequest = partial(
    http_protocol.WebRequest, parsePOSTFormSubmission=False
)
