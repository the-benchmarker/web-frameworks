import { Spear } from 'tspace-spear';
import uWS from 'uWebSockets.js';
import { readFile, rm } from 'node:fs/promises';
import * as contract from './contract.mjs';

const app = new Spear({ adapter: uWS });
app.useFileUpload({ removeTempFile: { remove: false } });
async function respond(ctx, action) {
  const { req, res } = ctx;
  let response;
  try {
    if (action === 'upload') {
      if (contract.mediaType(req.headers['content-type']) !== 'multipart/form-data') response = new Response(null, { status: 415 });
      else {
        const files = ctx.files?.file ?? [];
        const selected = (Array.isArray(files) ? files : [files]).filter((file) => file?.name);
        response = selected.length === 1 && !Object.hasOwn(ctx.body ?? {}, 'file')
          ? contract.hashBytes(await readFile(selected[0].tempFilePath)) : new Response(null, { status: 400 });
      }
    } else {
      response = await contract[action](action === 'user' ? ctx.params.id : contract.requestFromNode(req.http));
    }
  } catch { response = new Response(null, { status: 400 }); }
  finally {
    if (action === 'upload') {
      const files = Object.values(ctx.files ?? {}).flat();
      await Promise.allSettled(files.filter((file) => file?.tempFilePath).map((file) => rm(file.tempFilePath, { force: true })));
    }
  }
  res.setStatusCode(response.status);
  for (const [key, value] of response.headers) res.setHeader(key, value);
  res.end(Buffer.from(await response.arrayBuffer()));
}
app.get('/', (ctx) => respond(ctx, 'home'));
app.get('/user/:id', (ctx) => respond(ctx, 'user'));
app.post('/user', (ctx) => respond(ctx, 'createUser'));
app.get('/serialization', (ctx) => respond(ctx, 'serialize'));
app.post('/deserialization', (ctx) => respond(ctx, 'deserialize'));
app.post('/upload', (ctx) => respond(ctx, 'upload'));
app.listen(3000, () => {});
export default app;
