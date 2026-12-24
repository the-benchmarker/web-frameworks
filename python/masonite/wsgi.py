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


# Masonite eagerly parses request bodies. Keep the original stream for the
# benchmark handlers so malformed JSON and repeated multipart fields can be
# handled with the scenario's status codes.
from io import BytesIO

_masonite_application = application


def application(environ, start_response):
    if environ.get("REQUEST_METHOD") == "POST" and environ.get("PATH_INFO") in ("/deserialization", "/upload"):
        env = environ.copy()
        stream = env["wsgi.input"]
        length = env.get("CONTENT_LENGTH")
        if env.get("wsgi.input_terminated"):
            body = stream.read()
        else:
            body = stream.read(int(length)) if length and length.isdecimal() else b""
        env["contract.body"] = body
        env["contract.content_type"] = env.pop("CONTENT_TYPE", None)
        env["CONTENT_LENGTH"] = "0"
        env["wsgi.input"] = BytesIO(b"")
        return _masonite_application(env, start_response)
    return _masonite_application(environ, start_response)
