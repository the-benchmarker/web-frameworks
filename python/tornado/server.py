import hashlib
import json
import re
from decimal import Decimal, InvalidOperation
from urllib.parse import parse_qsl


def media_type(value):
    return (value or '').split(';', 1)[0].strip().lower()


def json_type(value):
    media = media_type(value)
    return media in ('application/json', 'text/x-json', 'application/jsonrequest') or media.endswith('+json')


def valid_id(value):
    return isinstance(value, str) and re.fullmatch(r'[0-9]{8}', value) is not None


def seed_from_query(query):
    pairs = parse_qsl(query, keep_blank_values=True)
    if len(pairs) != 1 or pairs[0][0] != 'seed':
        raise ValueError('invalid query')
    seed = pairs[0][1]
    if not re.fullmatch(r'[a-z]{8}', seed):
        raise ValueError('invalid seed')
    return seed


def deserialize(raw):
    body = json.loads(raw, parse_float=Decimal, parse_constant=lambda _: None)
    if not isinstance(body, dict) or not isinstance(body.get('items'), list) or len(body['items']) != 100:
        raise ValueError('invalid items')
    checksum = 0
    for item in body['items']:
        value = item.get('id') if isinstance(item, dict) else None
        if isinstance(value, bool) or not isinstance(value, (int, Decimal)) or not 0 <= value <= 1000000 or value != int(value):
            raise ValueError('invalid id')
        checksum += int(value)
    return {'count': 100, 'checksum': checksum}


def sample(chunks):
    digest = hashlib.sha256()
    first = last = None
    for chunk in chunks:
        if chunk:
            if first is None:
                first = chunk[0]
            last = chunk[-1]
            digest.update(chunk)
    return {'first_byte': first, 'last_byte': last, 'checksum': digest.hexdigest()}

import tornado.httpserver
import tornado.ioloop
import tornado.web


class Handler(tornado.web.RequestHandler):
    def write_json(self, value):
        self.set_header('Content-Type', 'application/json')
        self.write(json.dumps(value, separators=(',', ':')))


class Index(Handler):
    def get(self):
        pass


class User(Handler):
    def get(self, id):
        if not valid_id(id):
            raise tornado.web.HTTPError(400)
        self.write_json({'id': id})

    def post(self):
        raise tornado.web.HTTPError(405)


class CreateUser(Handler):
    def post(self):
        pass


class Serialize(Handler):
    def get(self):
        try:
            seed = seed_from_query(self.request.query)
        except ValueError:
            raise tornado.web.HTTPError(400)
        self.write_json([{'seed': seed} for _ in range(100)])


class Deserialize(Handler):
    def post(self):
        if not json_type(self.request.headers.get('Content-Type')):
            raise tornado.web.HTTPError(415)
        if self.request.query:
            raise tornado.web.HTTPError(400)
        try:
            result = deserialize(self.request.body)
        except (ValueError, TypeError, InvalidOperation, OverflowError):
            raise tornado.web.HTTPError(400)
        self.write_json(result)


class Upload(Handler):
    def post(self):
        if media_type(self.request.headers.get('Content-Type')) != 'multipart/form-data':
            raise tornado.web.HTTPError(415)
        files = [f for f in self.request.files.get('file', []) if f.filename]
        if len(files) != 1 or self.request.body_arguments.get('file'):
            raise tornado.web.HTTPError(400)
        self.write_json(sample([files[0].body]))


def main():
    app = tornado.web.Application(log_function=lambda handler: None, handlers=[
        (r'/', Index), (r'/user', CreateUser), (r'/user/([^/]+)', User),
        (r'/serialization', Serialize), (r'/deserialization', Deserialize), (r'/upload', Upload),
    ])
    server = tornado.httpserver.HTTPServer(app)
    server.bind(3000)
    server.start(0)
    tornado.ioloop.IOLoop.current().start()


if __name__ == '__main__':
    main()
