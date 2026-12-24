import { Yume } from 'yume-server';
import * as contract from './contract.mjs';
const app = new Yume();
async function handle(req, res, action) {
  const url = req.url;
  const method = req.method;
  const id = action === 'user' ? req.getParams().id : undefined;
  const headers = {};
  req.forEach((key, value) => { headers[key] = value; });
  let aborted = false;
  res.onAborted(() => { aborted = true; });
  try {
    let body;
    if (method === 'POST' && action !== 'createUser') {
      const chunks = [];
      await new Promise((resolve) => res.onData((chunk, last) => {
        chunks.push(Buffer.from(chunk.slice(0))); if (last) resolve();
      }));
      body = Buffer.concat(chunks);
    }
    const result = await contract[action](action === 'user' ? id : contract.requestFromParts(url, headers, body, method));
    const data = await result.text();
    if (!aborted) res.cork(() => {
      res.writeStatus(String(result.status));
      for (const [key, value] of result.headers) res.writeHeader(key, value);
      res.end(data);
    });
  } catch { if (!aborted) res.cork(() => { res.writeStatus('400'); res.end(); }); }
}
app.get('/', (req, res) => handle(req, res, 'home'));
app.get('/user/:id', (req, res) => handle(req, res, 'user'));
app.post('/user', (req, res) => handle(req, res, 'createUser'));
app.get('/serialization', (req, res) => handle(req, res, 'serialize'));
app.post('/deserialization', (req, res) => handle(req, res, 'deserialize'));
app.post('/upload', (req, res) => handle(req, res, 'upload'));
app.listen(3000, () => {});
