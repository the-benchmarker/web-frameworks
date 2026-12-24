import multiprocessing
from io import BytesIO
from urllib.parse import urlsplit
from oxapy import Oxapy, Router, Response, Status, get, post
from contract import reply, file_reply


def send(result):
    status, headers, body = result
    code = {200: Status.OK, 400: Status.BAD_REQUEST, 415: Status.UNSUPPORTED_MEDIA_TYPE, 404: Status.NOT_FOUND}[status]
    return Response(body, status=code, content_type=headers.get('Content-Type', 'text/plain'))


@get("/")
def index(request):
    return send(reply('empty'))


@get("/user/{id}")
def user(request, id: str):
    return send(reply('user', id=id))


@post("/user")
def create(request):
    return send(reply('empty'))


@get("/serialization")
def serialize(request):
    return send(reply('serialize', query=urlsplit(request.uri).query))


@post("/deserialization")
def deserialize(request):
    data = request.data
    if data is None and len(request.form) == 1:
        key, value = next(iter(request.form.items()))
        if not value:
            data = key
    return send(reply('deserialize', query=urlsplit(request.uri).query,
                      content_type=request.headers.get('content-type'), body=data or b''))


@post("/upload")
def upload(request):
    content_type = request.headers.get('content-type')
    file = request.files.get('file')
    files = [(file.name, BytesIO(file.content))] if file else []
    fields = [True] if 'file' in request.form else []
    return send(file_reply(content_type, files, fields))


def main():
    (Oxapy(("0.0.0.0", 3000)).max_connections(1024).channel_capacity(1024)
     .attach(Router().routes([index, user, create, serialize, deserialize, upload]))
     .run(workers=1, processes=multiprocessing.cpu_count()))


if __name__ == "__main__":
    main()
