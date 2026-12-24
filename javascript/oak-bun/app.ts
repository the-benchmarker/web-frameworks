import { Application, Router } from '@oak/oak';
import * as contract from './contract.mjs';

const app = new Application();
const router = new Router();

async function respond(ctx, action) {
  const request = {
    url: ctx.request.url.href,
    headers: ctx.request.headers,
    json: async () => JSON.parse(await ctx.request.body.text()),
    formData: () => ctx.request.body.formData(),
  };
  const response = await action(request, ctx.params.id);
  ctx.response.status = response.status;
  for (const [key, value] of response.headers) ctx.response.headers.set(key, value);
  ctx.response.body = new Uint8Array(await response.arrayBuffer());
}
router.get('/', (ctx) => respond(ctx, () => contract.home()));
router.post('/user', (ctx) => respond(ctx, () => contract.createUser()));
router.get('/user/:id', (ctx) => respond(ctx, (_req, id) => contract.user(id)));
router.get('/serialization', (ctx) => respond(ctx, contract.serialize));
router.post('/deserialization', (ctx) => respond(ctx, contract.deserialize));
router.post('/upload', (ctx) => respond(ctx, contract.upload));
app.use(router.routes());

app.listen({ port: 3000 });
