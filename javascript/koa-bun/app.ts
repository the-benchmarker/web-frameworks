import Koa from 'koa';
import Router from '@koa/router';
import multer from '@koa/multer';
import { createHash } from 'node:crypto';
import { text } from 'node:stream/consumers';

const app = new Koa({ silent: true });
const router = new Router();
const parseUpload = multer().any();
const media = (value) => (value ?? '').split(';', 1)[0].trim().toLowerCase();
const jsonType = (type) => type === 'application/json' || type === 'application/jsonrequest' || type === 'text/x-json' || /^[^/\s]+\/[^/\s]+\+json$/.test(type);
const bad = (ctx, status = 400) => { ctx.status = status; ctx.body = ''; };

router.get('/', (ctx) => { ctx.body = ''; });
router.post('/user', (ctx) => { ctx.body = ''; });
router.get('/user/:id', (ctx) => {
  const id = ctx.params.id;
  if (id.length !== 8 || !/^[0-9]{8}$/.test(id)) return bad(ctx);
  ctx.body = { id };
});
router.get('/serialization', (ctx) => {
  const entries = [...new URLSearchParams(ctx.querystring)];
  if (entries.length !== 1 || entries[0][0] !== 'seed' || entries[0][1].length !== 8 || !/^[a-z]{8}$/.test(entries[0][1])) return bad(ctx);
  ctx.body = Array.from({ length: 100 }, () => ({ seed: entries[0][1] }));
});
router.post('/deserialization', async (ctx) => {
  if (!jsonType(media(ctx.get('content-type')))) return bad(ctx, 415);
  if (ctx.querystring) return bad(ctx);
  try {
    const body = JSON.parse(await text(ctx.req));
    if (!Array.isArray(body?.items) || body.items.length !== 100) return bad(ctx);
    let checksum = 0;
    for (const item of body.items) {
      if (!Number.isInteger(item?.id) || item.id < 0 || item.id > 1000000) return bad(ctx);
      checksum += item.id;
    }
    ctx.body = { count: 100, checksum };
  } catch { bad(ctx); }
});
router.post('/upload', async (ctx) => {
  if (media(ctx.get('content-type')) !== 'multipart/form-data') return bad(ctx, 415);
  try {
    await parseUpload(ctx, async () => {});
    const files = (ctx.request.files ?? []).filter((f) => f.fieldname === 'file' && f.originalname !== '');
    if (files.length !== 1 || Object.hasOwn(ctx.request.body ?? {}, 'file')) return bad(ctx);
    const bytes = files[0].buffer;
    ctx.body = { first_byte: bytes.length ? bytes[0] : null, last_byte: bytes.length ? bytes[bytes.length - 1] : null,
      checksum: createHash('sha256').update(bytes).digest('hex') };
  } catch { bad(ctx); }
});

app.use(router.routes()).use(router.allowedMethods()).listen(3000);
