import { Hono } from 'hono';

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
  if (
    type !== 'application/json' &&
    type !== 'text/x-json' &&
    type !== 'application/jsonrequest' &&
    !/^[^/\s]+\/[^/\s]+\+json$/.test(type)
  ) {
    return c.body(null, 415);
  }
  if ([...new URL(c.req.url).searchParams].length !== 0) return c.body(null, 400);

  let body: unknown;
  try {
    body = await c.req.json();
  } catch {
    return c.body(null, 400);
  }
  if (
    !body ||
    typeof body !== 'object' ||
    Array.isArray(body) ||
    !('items' in body) ||
    !Array.isArray(body.items) ||
    body.items.length !== 100
  )
    return c.body(null, 400);
  let checksum = 0;
  for (const item of body.items) {
    if (
      !item ||
      typeof item !== 'object' ||
      Array.isArray(item) ||
      typeof item.id !== 'number' ||
      !Number.isInteger(item.id) ||
      item.id < 0 ||
      item.id > 1000000
    )
      return c.body(null, 400);
    checksum += item.id;
  }
  return c.json({ count: 100, checksum });
});

app.post('/upload', async (c) => {
  const contentType = c.req.header('content-type') ?? '';
  const type = contentType.split(';', 1)[0].trim().toLowerCase();
  if (type !== 'multipart/form-data') return c.body(null, 415);
  const boundary = /;\s*boundary\s*=\s*(?:"([^"]*)"|([^\s;]*))(?=\s*(?:;|$))/i.exec(contentType);
  const value = boundary?.[1] ?? boundary?.[2] ?? '';
  if (
    !/^[0-9A-Za-z'()+_,.\/:=? -]{0,69}[0-9A-Za-z'()+_,.\/:=?-]$/.test(value) ||
    (boundary?.[1] === undefined && !/^[!#$%&'*+\-.^_`|~0-9A-Za-z]+$/.test(value))
  )
    return c.body(null, 400);

  let bytes: Uint8Array<ArrayBuffer> | undefined;
  try {
    const form = await c.req.raw.formData();
    for (const part of form.getAll('file')) {
      // Bun represents an unselected file with an undefined name.
      if (part instanceof File && !part.name) continue;
      if (bytes !== undefined || !(part instanceof File)) return c.body(null, 400);
      bytes = new Uint8Array(await part.arrayBuffer());
    }
  } catch {
    return c.body(null, 400);
  }
  if (bytes === undefined) return c.body(null, 400);
  const checksum = new Bun.CryptoHasher('sha256').update(bytes).digest('hex');
  return c.json({
    first_byte: bytes.length ? bytes[0] : null,
    last_byte: bytes.length ? bytes[bytes.length - 1] : null,
    checksum,
  });
});

Bun.serve({ port: 3000, reusePort: true, fetch: app.fetch });
