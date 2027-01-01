"""Serve the six v2 benchmark routes with Tornado."""
import logging

logging.disable(logging.CRITICAL)

import tornado.httpserver
import tornado.ioloop
import tornado.web

from benchmark import (
    compute_upload, is_json_media_type, is_multipart_form_data, json_dumps,
    media_type, serialization_response, validate_boundary,
    validate_deserialization, validate_user_id,
)

class BaseHandler(tornado.web.RequestHandler):
    def _json(self, data: object, status: int = 200) -> None:
        self.set_status(status)
        self.set_header("Content-Type", "application/json")
        self.write(json_dumps(data).decode())

class IndexHandler(BaseHandler):
    def get(self) -> None:
        self.set_status(200)
        self.finish()

class UserHandler(BaseHandler):
    def post(self) -> None:
        self.set_status(200)
        self.finish()

class UserInfoHandler(BaseHandler):
    def get(self, user_id: str) -> None:
        result = validate_user_id(user_id)
        if result is None:
            self.set_status(400)
            self.finish()
            return
        self._json(result)

class SerializationHandler(BaseHandler):
    def get(self) -> None:
        args = self.request.query_arguments
        seed_values = args.get("seed", [])
        seed = seed_values[0].decode() if seed_values else None
        count = sum(len(v) for v in args.values())
        result = serialization_response(seed, count)
        if result is None:
            self.set_status(400)
            self.finish()
            return
        self._json(result)

class DeserializationHandler(BaseHandler):
    def post(self) -> None:
        mt = media_type(self.request.headers.get("Content-Type"))
        if not is_json_media_type(mt):
            self.set_status(415)
            self.finish()
            return
        if self.request.query_arguments:
            self.set_status(400)
            self.finish()
            return
        result = validate_deserialization(self.request.body)
        if result is None:
            self.set_status(400)
            self.finish()
            return
        self._json(result)

class UploadHandler(BaseHandler):
    def post(self) -> None:
        ct = self.request.headers.get("Content-Type", "")
        if not is_multipart_form_data(media_type(ct)):
            self.set_status(415)
            self.finish()
            return
        if validate_boundary(ct) is None:
            self.set_status(400)
            self.finish()
            return
        files = self.request.files.get("file", [])
        if "file" in self.request.body_arguments:
            self.set_status(400)
            self.finish()
            return
        selected = [f for f in files if f.get("filename")]
        if len(selected) != 1:
            self.set_status(400)
            self.finish()
            return
        self._json(compute_upload(selected[0]["body"]))

def main() -> None:
    app = tornado.web.Application(
        log_function=lambda h: None,
        handlers=[
            (r"/", IndexHandler),
            (r"/user", UserHandler),
            (r"/user/([^/]+)", UserInfoHandler),
            (r"/serialization", SerializationHandler),
            (r"/deserialization", DeserializationHandler),
            (r"/upload", UploadHandler),
        ],
    )
    server = tornado.httpserver.HTTPServer(app)
    server.bind(3000)
    # start(1) runs in the current process without forking (Windows-compatible).
    # start(0) would fork cpu_count() workers, which fails on Windows.
    server.start(1)
    tornado.ioloop.IOLoop.current().start()

if __name__ == "__main__":
    main()
