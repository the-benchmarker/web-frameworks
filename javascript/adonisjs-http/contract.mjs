import { createHash } from 'node:crypto';

const empty = (status = 200) => new Response(null, { status });
const json = (value) => Response.json(value);
const media = (request) => (request.headers.get('content-type') ?? '').split(';', 1)[0].trim().toLowerCase();
const jsonType = (type) => type === 'application/json' || type === 'application/jsonrequest' || type === 'text/x-json' || /^[^/\s]+\/[^/\s]+\+json$/.test(type);

export const home = () => empty();
export const createUser = () => empty();
export function user(id) {
  return typeof id === 'string' && /^[0-9]{8}$/.test(id) && id.length === 8 ? json({ id }) : empty(400);
}
export function serialize(request) {
  const entries = [...new URL(request.url).searchParams];
  if (entries.length !== 1 || entries[0][0] !== 'seed' || entries[0][1].length !== 8 || !/^[a-z]{8}$/.test(entries[0][1])) return empty(400);
  return json(Array.from({ length: 100 }, () => ({ seed: entries[0][1] })));
}
export async function deserialize(request) {
  if (!jsonType(media(request))) return empty(415);
  if (new URL(request.url).search) return empty(400);
  try {
    const body = await request.json();
    if (!Array.isArray(body?.items) || body.items.length !== 100) return empty(400);
    let checksum = 0;
    for (const item of body.items) {
      if (!Number.isInteger(item?.id) || item.id < 0 || item.id > 1000000) return empty(400);
      checksum += item.id;
    }
    return json({ count: 100, checksum });
  } catch { return empty(400); }
}
export async function upload(request) {
  if (media(request) !== 'multipart/form-data') return empty(415);
  try {
    const form = await request.formData();
    const files = form.getAll('file').filter((p) => typeof p === 'string' || p.name !== '');
    if (files.length !== 1 || typeof files[0] === 'string') return empty(400);
    const hash = createHash('sha256');
    let first = null, last = null;
    for await (const chunk of files[0].stream()) {
      if (!chunk.length) continue;
      if (first === null) first = chunk[0];
      last = chunk[chunk.length - 1];
      hash.update(chunk);
    }
    return json({ first_byte: first, last_byte: last, checksum: hash.digest('hex') });
  } catch { return empty(400); }
}

import { Readable } from 'node:stream';

export function requestFromNode(req, body) {
  const headers = new Headers();
  for (const [key, value] of Object.entries(req.headers ?? {})) {
    if (value !== undefined) headers.set(key, Array.isArray(value) ? value.join(', ') : value);
  }
  const method = req.method ?? 'GET';
  const init = { method, headers };
  if (method !== 'GET' && method !== 'HEAD') {
    init.body = body !== undefined ? body : Readable.toWeb(req);
    init.duplex = 'half';
  }
  return new Request(new URL(req.originalUrl ?? req.url ?? '/', 'http://localhost'), init);
}
export async function writeNode(res, response) {
  const data = Buffer.from(await response.arrayBuffer());
  res.statusCode = response.status;
  for (const [key, value] of response.headers) res.setHeader(key, value);
  res.end(data);
}
export function nodeHandler(action) {
  return async (req, res) => {
    try {
      const result = await action(requestFromNode(req), req.params?.id);
      await writeNode(res, result);
    } catch {
      if (!res.headersSent) { res.statusCode = 400; res.end(); }
    }
  };
}
export function hashBytes(bytes) {
  return Response.json({
    first_byte: bytes.length ? bytes[0] : null,
    last_byte: bytes.length ? bytes[bytes.length - 1] : null,
    checksum: createHash('sha256').update(bytes).digest('hex'),
  });
}
export async function selectedFile(files, hasText = false) {
  const selected = (files ?? []).filter((file) => file && file.name !== '');
  if (hasText || selected.length !== 1) return empty(400);
  const bytes = new Uint8Array(await selected[0].arrayBuffer());
  return hashBytes(bytes);
}
export function mediaType(value) {
  return (value ?? '').split(';', 1)[0].trim().toLowerCase();
}
export function requestFromParts(url, headers, body, method = 'POST') {
  const init = { method, headers };
  if (method !== 'GET' && method !== 'HEAD' && body !== undefined) init.body = body;
  return new Request(new URL(url, 'http://localhost'), init);
}
