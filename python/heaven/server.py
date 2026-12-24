from heaven import Router
from contract import CaptureBody, from_scope

router = Router()

def send(res, route, id=None):
    status, headers, body = from_scope(route, id)
    return res.out(status, body, headers)

async def index(req, res, ctx): return send(res, 'empty')
async def user(req, res, ctx): return send(res, 'user', req.params.get('id'))
async def create(req, res, ctx): return send(res, 'empty')
async def serialize(req, res, ctx): return send(res, 'serialize')
async def deserialize(req, res, ctx): return send(res, 'deserialize')
async def upload(req, res, ctx): return send(res, 'upload')

router.GET('/', index)
router.GET('/user/:id', user)
router.POST('/user', create)
router.GET('/serialization', serialize)
router.POST('/deserialization', deserialize)
router.POST('/upload', upload)
app = CaptureBody(router)
