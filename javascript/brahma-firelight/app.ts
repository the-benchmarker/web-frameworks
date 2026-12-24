import { createApp } from 'brahma-firelight';
import * as contract from './contract.ts';
const app = createApp();
function respond(req: any, res: any, response: Response) {
  return response.arrayBuffer().then((bytes) => res.send(response.status, Object.fromEntries(response.headers), Buffer.from(bytes)));
}
async function request(req: any) {
  const url = new URL(req.url ?? req.path, 'http://localhost');
  if (!req.url) for (const [key, value] of Object.entries(req.query ?? {})) url.searchParams.append(key, String(value));
  return contract.requestFromParts(url.href, req.headers, req.body, req.method);
}
app.get('/', (ctx) => respond(ctx.req, ctx.res, contract.home()));
app.get('/user/:id', (ctx) => respond(ctx.req, ctx.res, contract.user(ctx.req.params?.id)));
app.post('/user', (ctx) => respond(ctx.req, ctx.res, contract.createUser()));
app.get('/serialization', async (ctx) => respond(ctx.req, ctx.res, contract.serialize(await request(ctx.req))));
app.post('/deserialization', async (ctx) => respond(ctx.req, ctx.res, await contract.deserialize(await request(ctx.req))));
app.post('/upload', async (ctx) => respond(ctx.req, ctx.res, await contract.upload(await request(ctx.req))));
app.listen(3000, '0.0.0.0', true);
