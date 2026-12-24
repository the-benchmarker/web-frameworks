import { createHash } from 'node:crypto';
import { readFile, unlink } from 'node:fs/promises';
import { Readable } from 'node:stream';
import type { HttpContext } from '@adonisjs/core/http';

const media = (value: string | undefined) => (value ?? '').split(';', 1)[0].trim().toLowerCase();
const jsonType = (value: string) => value === 'application/json' || value === 'text/x-json' ||
  value === 'application/jsonrequest' || /^[^/\s]+\/[^/\s]+\+json$/.test(value);

export function home({ response }: HttpContext) { return response.status(200).send(''); }
export function user({ params, response }: HttpContext) {
  const id = String(params.id ?? '');
  return /^[0-9]{8}$/.test(id) && id.length === 8 ? response.ok({ id }) : response.status(400).send('');
}
export function serialize({ request, response }: HttpContext) {
  const entries = [...new URL(request.url(true), 'http://localhost').searchParams];
  if (entries.length !== 1 || entries[0][0] !== 'seed' || !/^[a-z]{8}$/.test(entries[0][1]) || entries[0][1].length !== 8)
    return response.status(400).send('');
  return response.ok(Array.from({ length: 100 }, () => ({ seed: entries[0][1] })));
}
export async function deserialize({ request, response }: HttpContext) {
  if (!jsonType(media(request.header('content-type')))) return response.status(415).send('');
  if (new URL(request.url(true), 'http://localhost').search) return response.status(400).send('');
  try {
    const chunks: Buffer[] = [];
    for await (const chunk of request.request as Readable) chunks.push(Buffer.from(chunk));
    const body = JSON.parse(Buffer.concat(chunks).toString('utf8'));
    if (!Array.isArray(body?.items) || body.items.length !== 100) throw new Error();
    let checksum = 0;
    for (const item of body.items) {
      if (!Number.isInteger(item?.id) || item.id < 0 || item.id > 1000000) throw new Error();
      checksum += item.id;
    }
    return response.ok({ count: 100, checksum });
  } catch { return response.status(400).send(''); }
}
export async function upload({ request, response }: HttpContext) {
  if (media(request.header('content-type')) !== 'multipart/form-data') return response.status(415).send('');
  const all = Object.values(request.allFiles()).flat();
  try {
    const files = request.files('file').filter((file) => file.clientName !== '');
    if (files.length !== 1 || Object.hasOwn(request.body() ?? {}, 'file') || !files[0].tmpPath)
      return response.status(400).send('');
    const bytes = await readFile(files[0].tmpPath);
    return response.ok({
      first_byte: bytes.length ? bytes[0] : null,
      last_byte: bytes.length ? bytes[bytes.length - 1] : null,
      checksum: createHash('sha256').update(bytes).digest('hex'),
    });
  } catch { return response.status(400).send(''); }
  finally { await Promise.all(all.map((file) => file.tmpPath).filter((path): path is string => !!path).map((path) => unlink(path).catch(() => {}))); }
}
