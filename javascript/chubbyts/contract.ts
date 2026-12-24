import { createHash } from 'node:crypto';
import { Readable } from 'node:stream';
import type { IncomingMessage, ServerResponse } from 'node:http';

const empty = (status = 200) => new Response(null, { status });
const json = (value: unknown) => Response.json(value);
const media = (request: Request) => (request.headers.get('content-type') ?? '').split(';', 1)[0].trim().toLowerCase();
const jsonType = (type: string) => type === 'application/json' || type === 'application/jsonrequest' || type === 'text/x-json' || /^[^/\s]+\/[^/\s]+\+json$/.test(type);
export const home = () => empty();
export const createUser = () => empty();
export function user(id: unknown) {
  return typeof id === 'string' && id.length === 8 && /^[0-9]{8}$/.test(id) ? json({ id }) : empty(400);
}
export function serialize(request: Request) {
  const entries = [...new URL(request.url).searchParams];
  if (entries.length !== 1 || entries[0][0] !== 'seed' || entries[0][1].length !== 8 || !/^[a-z]{8}$/.test(entries[0][1])) return empty(400);
  return json(Array.from({ length: 100 }, () => ({ seed: entries[0][1] })));
}
export async function deserialize(request: Request) {
  if (!jsonType(media(request))) return empty(415);
  if (new URL(request.url).search) return empty(400);
  try {
    const body = await request.json() as { items?: unknown };
    if (!Array.isArray(body?.items) || body.items.length !== 100) return empty(400);
    let checksum = 0;
    for (const item of body.items) {
      if (!Number.isInteger(item?.id) || item.id < 0 || item.id > 1000000) return empty(400);
      checksum += item.id;
    }
    return json({ count: 100, checksum });
  } catch { return empty(400); }
}
export async function upload(request: Request) {
  if (media(request) !== 'multipart/form-data') return empty(415);
  try {
    const form = await request.formData();
    const files = form.getAll('file').filter((p) => typeof p === 'string' || p.name !== '');
    if (files.length !== 1 || typeof files[0] === 'string') return empty(400);
    const hash = createHash('sha256');
    let first: number | null = null, last: number | null = null;
    for await (const chunk of files[0].stream()) {
      if (!chunk.length) continue;
      first ??= chunk[0]; last = chunk[chunk.length - 1]; hash.update(chunk);
    }
    return json({ first_byte: first, last_byte: last, checksum: hash.digest('hex') });
  } catch { return empty(400); }
}
export function requestFromNode(req: IncomingMessage, body?: BodyInit) {
  const headers = new Headers();
  for (const [key, value] of Object.entries(req.headers)) {
    if (value !== undefined) headers.set(key, Array.isArray(value) ? value.join(', ') : value);
  }
  const method = req.method ?? 'GET';
  const init: RequestInit & { duplex?: 'half' } = { method, headers };
  if (method !== 'GET' && method !== 'HEAD') {
    init.body = body ?? Readable.toWeb(req) as ReadableStream<Uint8Array>;
    init.duplex = 'half';
  }
  return new Request(new URL((req as IncomingMessage & { originalUrl?: string }).originalUrl ?? req.url ?? '/', 'http://localhost'), init);
}
export async function writeNode(res: ServerResponse, response: Response) {
  const data = Buffer.from(await response.arrayBuffer());
  res.statusCode = response.status;
  for (const [key, value] of response.headers) res.setHeader(key, value);
  res.end(data);
}
export function mediaType(value?: string) { return (value ?? '').split(';', 1)[0].trim().toLowerCase(); }

export function hashBytes(bytes: Uint8Array) {
  return Response.json({ first_byte: bytes.length ? bytes[0] : null, last_byte: bytes.length ? bytes[bytes.length - 1] : null, checksum: createHash('sha256').update(bytes).digest('hex') });
}

export function requestFromParts(url: string, headers: HeadersInit, body?: BodyInit, method = 'POST') {
  const init: RequestInit = { method, headers };
  if (method !== 'GET' && method !== 'HEAD' && body !== undefined) init.body = body;
  return new Request(new URL(url, 'http://localhost'), init);
}
