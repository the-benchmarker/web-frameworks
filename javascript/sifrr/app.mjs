import { App } from '@sifrr/server';
import * as contract from './contract.mjs';
const app = new App();
async function handle(req, res, action) {
  const url = req.getUrl() + (req.getQuery() ? '?' + req.getQuery() : '');
  const method = req.getMethod().toUpperCase();
  const id = action === 'user' ? req.getParameter(0) : undefined;
  const headers = { 'content-type': req.getHeader('content-type') };
  try {
    let result;
    if (action === 'upload') {
      if (contract.mediaType(headers['content-type']) !== 'multipart/form-data') result = new Response(null, { status: 415 });
      else {
        const form = await res.body;
        const files = (Array.isArray(form.file) ? form.file : [form.file]).filter((f) => f?.originalname);
        result = files.length === 1 ? contract.hashBytes(files[0].buffer) : new Response(null, { status: 400 });
      }
    } else {
      const body = action === 'deserialize' ? await res.bodyBuffer : undefined;
      result = await contract[action](action === 'user' ? id : contract.requestFromParts(url, headers, body, method));
    }
    res.status(result.status);
    for (const [key, value] of result.headers) res.setHeader(key, value);
    res.send(await result.text());
  } catch { res.status(400).send(''); }
}
app.get('/', (req, res) => handle(req, res, 'home'));
app.get('/user/:id', (req, res) => handle(req, res, 'user'));
app.post('/user', (req, res) => handle(req, res, 'createUser'));
app.get('/serialization', (req, res) => handle(req, res, 'serialize'));
app.post('/deserialization', (req, res) => handle(req, res, 'deserialize'));
app.post('/upload', (req, res) => handle(req, res, 'upload'));
app.listen(3000);
