import HyperExpress from 'hyper-express';
import { createHash } from 'node:crypto';

const app = new HyperExpress.Server();
const bad = (res, code = 400) => res.status(code).send('');
const media = (req) => (req.header('content-type') ?? '').split(';', 1)[0].trim().toLowerCase();
const jsonType = (type) => type === 'application/json' || type === 'application/jsonrequest' || type === 'text/x-json' || /^[^/\s]+\/[^/\s]+\+json$/.test(type);
const query = (req) => new URL(req.url, 'http://localhost').searchParams;
app.get('/', (_req, res) => res.send(''));
app.post('/user', (_req, res) => res.send(''));
app.get('/user/:id', (req, res) => {
  const id = req.path_parameters.id;
  if (id.length !== 8 || !/^[0-9]{8}$/.test(id)) return bad(res);
  return res.json({ id });
});
app.get('/serialization', (req, res) => {
  const entries = [...query(req)];
  if (entries.length !== 1 || entries[0][0] !== 'seed' || entries[0][1].length !== 8 || !/^[a-z]{8}$/.test(entries[0][1])) return bad(res);
  return res.json(Array.from({ length: 100 }, () => ({ seed: entries[0][1] })));
});
app.post('/deserialization', async (req, res) => {
  if (!jsonType(media(req))) return bad(res, 415);
  if ([...query(req)].length) return bad(res);
  try {
    const body = await req.json();
    if (!Array.isArray(body?.items) || body.items.length !== 100) return bad(res);
    let checksum = 0;
    for (const item of body.items) {
      if (!Number.isInteger(item?.id) || item.id < 0 || item.id > 1000000) return bad(res);
      checksum += item.id;
    }
    return res.json({ count: 100, checksum });
  } catch { return bad(res); }
});
app.post('/upload', async (req, res) => {
  if (media(req) !== 'multipart/form-data') return bad(res, 415);
  let result = null, invalid = false;
  try {
    await req.multipart(async (field) => {
      if (field.name !== 'file') return;
      if (field.file && !field.file.name) { for await (const _ of field.file.stream) {} return; }
      if (!field.file || result !== null) {
        invalid = true;
        if (field.file) for await (const _ of field.file.stream) {}
        return;
      }
      const hash = createHash('sha256');
      let first = null, last = null;
      for await (const chunk of field.file.stream) {
        if (!chunk.length) continue;
        if (first === null) first = chunk[0];
        last = chunk[chunk.length - 1];
        hash.update(chunk);
      }
      result = { first_byte: first, last_byte: last, checksum: hash.digest('hex') };
    });
    return invalid || !result ? bad(res) : res.json(result);
  } catch { return bad(res); }
});
app.listen(3000);
