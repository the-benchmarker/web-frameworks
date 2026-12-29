{{#language.version}}
FROM python:{{{.}}}-slim
{{/language.version}}
{{^language.version}}
FROM python:3.15-slim
{{/language.version}}

WORKDIR /usr/src/app

ARG DEBIAN_FRONTEND=noninteractive
RUN apt-get -qq update && \
  apt-get -qy install --no-install-recommends \
    curl && \
  {{#build_deps.length}}
  apt-get -y install {{#build_deps}}{{{.}}} {{/build_deps}} && \
  {{/build_deps.length}}
  rm -rf /var/lib/apt/lists/*

{{#files}}
  COPY {{source}} {{target}}
{{/files}}

RUN --mount=type=cache,id=pip-cache-3.14,target=/root/.cache/pip \
  pip install .

{{#bootstrap}}
  RUN {{{.}}}
{{/bootstrap}}

{{#environment}}
  ENV {{{.}}}
{{/environment}}

# Load before the application and in each server worker, after build tools have run.
COPY <<'PYTHON' /opt/benchmark/sitecustomize.py
import logging
logging.disable()

import sys

# Daphne (twisted) needs two contract fixes no application can make itself:
# it never sends a Date header, and it pre-parses multipart/form-data POST
# bodies, rejecting valid quoted boundaries with 400 before the application
# sees the request. Patch both when, and only when, daphne runs this process.
if any("daphne" in arg for arg in sys.argv):
    from email.utils import formatdate

    from daphne.http_protocol import WebRequest

    _web_request_init = WebRequest.__init__

    def _init_without_form_parsing(self, *args, **kwargs):
        kwargs["parsePOSTFormSubmission"] = False
        _web_request_init(self, *args, **kwargs)

    WebRequest.__init__ = _init_without_form_parsing

    _handle_reply = WebRequest.handle_reply

    def _handle_reply_with_date(self, message):
        if message.get("type") == "http.response.start":
            headers = list(message.get("headers") or [])
            if not any(name.lower() == b"date" for name, _ in headers):
                headers.append((b"date", formatdate(usegmt=True).encode("ascii")))
                message["headers"] = headers
        return _handle_reply(self, message)

    WebRequest.handle_reply = _handle_reply_with_date
PYTHON
# WSGI wrapper for the uWSGI engine: uWSGI never sends a Date header and does
# not expose chunked request bodies through wsgi.input, both of which the
# contract requires. The wrapper adds Date and re-injects chunked bodies (read
# through uWSGI's chunked input API) as a plain Content-Length body.
COPY <<'PYTHON' /opt/benchmark/uwsgi_wrapper.py
import io
import os
from email.utils import formatdate
from importlib import import_module

_module_name, _, _attr = os.environ.get("PYTHON_APP", "server:app").partition(":")
_application = getattr(import_module(_module_name), _attr or "application")


def app(environ, start_response):
    if "chunked" in environ.get("HTTP_TRANSFER_ENCODING", "").lower():
        import uwsgi

        body = b""
        while True:
            chunk = uwsgi.chunked_read()
            if not chunk:
                break
            body += chunk
        environ["wsgi.input"] = io.BytesIO(body)
        environ["CONTENT_LENGTH"] = str(len(body))
        environ.pop("HTTP_TRANSFER_ENCODING", None)

    def _start_response(status, headers, exc_info=None):
        if not any(name.lower() == "date" for name, _ in headers):
            headers = list(headers) + [("Date", formatdate(usegmt=True))]
        return start_response(status, headers, exc_info)

    return _application(environ, _start_response)
PYTHON
ENV PYTHONPATH=/opt/benchmark

HEALTHCHECK CMD curl --fail http://0.0.0.0:3000 || exit 1

ENTRYPOINT {{{command}}}
