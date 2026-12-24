import { Ignisia } from 'ignisia';
import * as contract from './contract.ts';
const request = async (ctx: any) => new Request(ctx.url.href, {
  method: 'POST', headers: ctx.header(), body: await ctx.arrayBuffer(),
});
new Ignisia()
  .get('/', () => contract.home())
  .get('/user/:id', (c) => contract.user(c.req.param('id')))
  .post('/user', () => contract.createUser())
  .get('/serialization', (c) => contract.serialize(new Request(c.req.url)))
  .post('/deserialization', async (c) => contract.deserialize(await request(c.req)))
  .post('/upload', async (c) => {
    if (contract.mediaType(c.req.header('content-type') ?? '') !== 'multipart/form-data') return new Response(null, { status: 415 });
    try {
      const form = await c.req.formData(true);
      const files = form.getAll('file').filter((f) => typeof f === 'string' || f.name !== '');
      if (files.length !== 1 || typeof files[0] === 'string') return new Response(null, { status: 400 });
      return contract.hashBytes(new Uint8Array(await files[0].arrayBuffer()));
    } catch { return new Response(null, { status: 400 }); }
  })
  .listen({ port: 3000, reusePort: true });
