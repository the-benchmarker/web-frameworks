import os
import veil
from contract import reply, raw_upload


def send(result):
    status, headers, body = result
    return veil.Response(body, status=status, headers=headers)


@veil.get("/", offload=False)
def index():
    return send(reply('empty'))


@veil.get("/user/{id}", offload=False)
def user(id: str):
    return send(reply('user', id=id))


@veil.post("/user", offload=False)
def create():
    return send(reply('empty'))


@veil.get("/serialization", offload=False)
def serialize(req: veil.Request):
    return send(reply('serialize', query=req.query))


@veil.post("/deserialization", offload=False)
def deserialize(req: veil.Request):
    return send(reply('deserialize', query=req.query, content_type=req.headers.get('content-type'), body=req.body))


@veil.post("/upload", offload=False)
def upload(req: veil.Request):
    return send(raw_upload(req.headers.get('content-type'), req.body))


veil.run(listen_cleartext="0.0.0.0:3000", threads=len(os.sched_getaffinity(0)),
         openapi=False, overrides={"access_log.enabled": False})
