import Hapi from '@hapi/hapi';
import { createHash } from 'node:crypto';

const server = Hapi.server({ host: '0.0.0.0', port: 3000, debug: false });
const media = (value) => (value ?? '').split(';', 1)[0].trim().toLowerCase();
const jsonType = (type) => type === 'application/json' || type === 'application/jsonrequest' || type === 'text/x-json' || /^[^/\s]+\/[^/\s]+\+json$/.test(type);
const bad = (h, code = 400) => h.response('').code(code);

server.route({ method: 'GET', path: '/', handler: (_req, h) => h.response('') });
server.route({ method: 'POST', path: '/user', handler: (_req, h) => h.response('') });
server.route({ method: 'GET', path: '/user/{id}', handler: (req, h) => {
  const { id } = req.params;
  return id.length === 8 && /^[0-9]{8}$/.test(id) ? { id } : bad(h);
} });
server.route({ method: 'GET', path: '/serialization', handler: (req, h) => {
  const entries = [...req.url.searchParams];
  if (entries.length !== 1 || entries[0][0] !== 'seed' || entries[0][1].length !== 8 || !/^[a-z]{8}$/.test(entries[0][1])) return bad(h);
  return Array.from({ length: 100 }, () => ({ seed: entries[0][1] }));
} });
server.route({ method: 'POST', path: '/deserialization', options: { payload: { parse: false, output: 'data' } }, handler: (req, h) => {
  if (!jsonType(media(req.headers['content-type']))) return bad(h, 415);
  if (req.url.search) return bad(h);
  try {
    const body = JSON.parse(req.payload.toString('utf8'));
    if (!Array.isArray(body?.items) || body.items.length !== 100) return bad(h);
    let checksum = 0;
    for (const item of body.items) {
      if (!Number.isInteger(item?.id) || item.id < 0 || item.id > 1000000) return bad(h);
      checksum += item.id;
    }
    return { count: 100, checksum };
  } catch { return bad(h); }
} });
server.route({ method: 'POST', path: '/upload', options: { payload: { parse: true, output: 'stream', multipart: { output: 'stream' }, allow: 'multipart/form-data' } }, handler: async (req, h) => {
  const part = req.payload?.file;
  const parts = (Array.isArray(part) ? part : [part]).filter((p) => p?.hapi?.filename !== '');
  if (parts.length !== 1 || !parts[0]?.hapi?.filename) return bad(h);
  const hash = createHash('sha256');
  let first = null, last = null;
  try {
    for await (const chunk of parts[0]) {
      if (!chunk.length) continue;
      if (first === null) first = chunk[0];
      last = chunk[chunk.length - 1];
      hash.update(chunk);
    }
    return { first_byte: first, last_byte: last, checksum: hash.digest('hex') };
  } catch { return bad(h); }
} });
await server.start();
