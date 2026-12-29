from masonite.foundation import Application, Kernel
from masonite.utils.location import base_path
from masonite.configuration import config
from Kernel import Kernel as ApplicationKernel

"""Start The Application Instance."""
application = Application(base_path())

application.remember = True

"""Now Bind important providers needed to make the framework work."""
application.register_providers(Kernel, ApplicationKernel)

"""Now Bind important application specific providers needed to make the application work."""
application.add_providers(*config("providers.providers"))

"""Preserve the raw request body for the v2 contract validators.

Masonite's InputBag eagerly parses and consumes wsgi.input while building
the Request, which both destroys the raw payload the benchmark validates
and raises on malformed input before any controller runs. Read the body up
front, keep a copy in the environ, and hide wsgi.input so the framework
never pre-parses it; controllers validate the preserved copy instead.
"""


def _preserve_raw_body(response_handler):
    def handler(environ, start_response):
        if environ.get("REQUEST_METHOD") in ("POST", "PUT", "PATCH"):
            stream = environ.get("wsgi.input")
            if stream is not None:
                try:
                    length = int(environ.get("CONTENT_LENGTH") or 0)
                except ValueError:
                    length = 0
                environ["benchmark.raw_body"] = (
                    stream.read(length) if length > 0 else stream.read()
                )
                environ.pop("wsgi.input", None)
        return response_handler(environ, start_response)

    return handler


application.set_response_handler(
    _preserve_raw_body(application.get_response_handler())
)
