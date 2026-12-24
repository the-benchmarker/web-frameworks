import { App } from '@ionited/mesh';
import * as contract from './contract.mjs';
const app = new App();
async function handle(req, res, action) {
  try {
    let result;
    if (action === 'upload') {
      if (contract.mediaType(req.headers()['content-type']) !== 'multipart/form-data') result = new Response(null, { status: 415 });
      else {
        const files = await req.files();
        const fields = await req.body();
        const selected = (Array.isArray(files.file) ? files.file : [files.file]).filter((f) => f?.filename);
        result = selected.length === 1 && !Object.hasOwn(fields, 'file')
          ? contract.hashBytes(new Uint8Array(selected[0].data)) : new Response(null, { status: 400 });
      }
    } else {
      const url = req.url() + (req.req.getQuery() ? '?' + req.req.getQuery() : '');
      const body = action === 'deserialize' ? await req.body() : undefined;
      const raw = Buffer.isBuffer(body) ? body : body === undefined ? undefined : JSON.stringify(body);
      const request = contract.requestFromParts(url, req.headers(), raw, req.method().toUpperCase());
      result = await contract[action](action === 'user' ? req.params().id : request);
    }
    res.status(result.status);
    for (const [key, value] of result.headers) res.header(key, value);
    res.send(await result.text());
  } catch { res.status(400).end(); }
}
app.get('/', (req, res) => handle(req, res, 'home'));
app.get('/user/:id', (req, res) => handle(req, res, 'user'));
app.post('/user', (req, res) => handle(req, res, 'createUser'));
app.get('/serialization', (req, res) => handle(req, res, 'serialize'));
app.post('/deserialization', (req, res) => handle(req, res, 'deserialize'));
app.post('/upload', (req, res) => handle(req, res, 'upload'));
app.listen(3000);
