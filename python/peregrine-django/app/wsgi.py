import io
import os

from django.core.wsgi import get_wsgi_application

os.environ.setdefault("DJANGO_SETTINGS_MODULE", "settings")

_django_app = get_wsgi_application()


def application(environ, start_response):
    if not environ.get("CONTENT_LENGTH") and environ.get("REQUEST_METHOD") == "POST":
        body = environ["wsgi.input"].read()
        environ["wsgi.input"] = io.BytesIO(body)
        environ["CONTENT_LENGTH"] = str(len(body))
    return _django_app(environ, start_response)
