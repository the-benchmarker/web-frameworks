// @deno-types="npm:@types/busboy@~1.5.4"
import Busboy from 'busboy';
import { Hono } from '@hono/hono';
import { createHash } from 'node:crypto';
import { Readable } from 'node:stream';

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
  const type = (c.req.header('content-type') ?? '').split(';', 1)[0].trim().toLowerCase();
  if (type !== 'multipart/form-data') return c.body(null, 415);

  const hash = createHash('sha256');
  let firstByte: number | null = null;
  let lastByte: number | null = null;
  try {
    const parser = Busboy({ headers: { 'content-type': c.req.header('content-type') } });
    let found = false;
    let invalid = false;
    await new Promise<void>((resolve, reject) => {
      parser.on('field', (name) => {
        if (name === 'file') invalid = true;
      });
      parser.on('file', (name, stream, info) => {
        stream.on('error', reject);
        if (name !== 'file' || info.filename === undefined) return stream.resume();
        if (found) {
          invalid = true;
          return stream.resume();
        }
        found = true;
        stream.on('data', (chunk: Uint8Array) => {
          if (chunk.length === 0) return;
          if (firstByte === null) firstByte = chunk[0];
          lastByte = chunk[chunk.length - 1];
          hash.update(chunk);
        });
      });
      parser.on('error', reject);
      parser.on('finish', resolve);
      Readable.from(c.req.raw.body!).on('error', reject).pipe(parser);
    });
    if (invalid || !found) return c.body(null, 400);
  } catch {
    return c.body(null, 400);
  }
  return c.json({
    first_byte: firstByte,
    last_byte: lastByte,
    checksum: hash.digest('hex'),
  });
});

export default app;
