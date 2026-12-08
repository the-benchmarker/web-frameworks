import { parseMultipartRequest } from '@mjackson/multipart-parser';
import { Hono } from 'hono';
import { serve } from 'bun';

const app = new Hono();
app.onError((_error, c) => c.body(null, 500));

app.get('/', (c) => c.body(null, 200));
app.post('/user', (c) => c.body(null, 200));

app.get('/user/:id', (c) => {
  const id = c.req.param('id');
  if (id.length !== 8 || !/^[0-9]{8}$/.test(id)) return c.body(null, 400);
  return c.json({ id });
});

app.get('/serialization', (c) => {
  const params = new URL(c.req.url).searchParams;
  const entries = [...params.entries()];
  if (entries.length !== 1 || entries[0][0] !== 'seed') return c.body(null, 400);
  const seed = entries[0][1];
  if (seed.length !== 8 || !/^[a-z]{8}$/.test(seed)) return c.body(null, 400);
  return c.json(Array.from({ length: 100 }, () => ({ seed })));
});

app.post('/deserialization', async (c) => {
  const type = (c.req.header('content-type') ?? '').split(';', 1)[0].trim().toLowerCase();
  if (type !== 'application/json' && type !== 'text/x-json' &&
      type !== 'application/jsonrequest' && !/^[^/\s]+\/[^/\s]+\+json$/.test(type)) {
    return c.body(null, 415);
  }
  if ([...new URL(c.req.url).searchParams].length !== 0) return c.body(null, 400);

  let body: unknown;
  try {
    body = await c.req.json();
  } catch {
    return c.body(null, 400);
  }
  if (!body || typeof body !== 'object' || Array.isArray(body) || !('items' in body) ||
      !Array.isArray(body.items) || body.items.length !== 100) return c.body(null, 400);
  let checksum = 0;
  for (const item of body.items) {
    if (!item || typeof item !== 'object' || Array.isArray(item) ||
        typeof item.id !== 'number' || !Number.isInteger(item.id) || item.id < 0 || item.id > 1000000) return c.body(null, 400);
    checksum += item.id;
  }
  return c.json({ count: 100, checksum });
});

app.post('/upload', async (c) => {
  const type = (c.req.header('content-type') ?? '').split(';', 1)[0].trim().toLowerCase();
  if (type !== 'multipart/form-data') return c.body(null, 415);

  let bytes: Uint8Array<ArrayBuffer> | undefined;
  try {
    // Native FormData parsers differ across runtimes on malformed and valid uploads.
    for await (const part of parseMultipartRequest(c.req.raw, { maxFileSize: Infinity })) {
      if (part.name !== 'file' || part.filename === '') continue;
      if (bytes !== undefined || part.filename === undefined) return c.body(null, 400);
      bytes = new Uint8Array(part.bytes);
    }
  } catch {
    return c.body(null, 400);
  }
  if (bytes === undefined) return c.body(null, 400);
  const digest = new Uint8Array(await crypto.subtle.digest('SHA-256', bytes));
  const checksum = Array.from(digest, (byte) => byte.toString(16).padStart(2, '0')).join('');
  return c.json({
    first_byte: bytes.length ? bytes[0] : null,
    last_byte: bytes.length ? bytes[bytes.length - 1] : null,
    checksum,
  });
});

serve({ port: 3000, reusePort: true, fetch: app.fetch });
