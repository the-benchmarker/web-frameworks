import { Elysia } from 'elysia';
import { Readable } from 'node:stream';
import { summarizeUpload as readUpload } from './upload.mjs';

const jsonMediaType = /^(?:application\/(?:json|jsonrequest)|text\/x-json|[^/\s]+\/[^/\s]+\+json)$/i;

function mediaType(request: Request) {
  return (request.headers.get('content-type') ?? '').split(';', 1)[0].trim().toLowerCase();
}

function summarize(body: unknown) {
  if (
    typeof body !== 'object' ||
    body === null ||
    !('items' in body) ||
    !Array.isArray(body.items) ||
    body.items.length !== 100
  )
    return null;

  let checksum = 0;
  const items: unknown[] = body.items;
  for (const item of items) {
    const id = typeof item === 'object' && item !== null && 'id' in item ? item.id : undefined;
    if (typeof id !== 'number' || !Number.isInteger(id) || id < 0 || id > 1000000) return null;
    checksum += id;
  }
  return { count: items.length, checksum };
}

function summarizeUpload(request: Request) {
  if (!request.body) return null;
  return readUpload(Readable.from(request.body), request.headers.get('content-type'));
}

const app = new Elysia()
  .get('/', '')
  .post('/user', '')
  .get('/user/:id', ({ params: { id }, status }) => {
    if (id.length !== 8 || !/^[0-9]{8}$/.test(id)) return status(400, '');
    return { id };
  })
  .get('/serialization', ({ request, status }) => {
    const query = new URL(request.url).searchParams;
    const seed = query.get('seed');
    if (query.size !== 1 || seed === null || seed.length !== 8 || !/^[a-z]{8}$/.test(seed)) {
      return status(400, '');
    }
    return Array.from({ length: 100 }, () => ({ seed }));
  })
  .post(
    '/deserialization',
    async ({ request, status }) => {
      if (!jsonMediaType.test(mediaType(request))) return status(415, '');
      if (new URL(request.url).searchParams.size !== 0) return status(400, '');

      let body: unknown;
      try {
        body = await request.json();
      } catch {
        return status(400, '');
      }

      return summarize(body) ?? status(400, '');
    },
    { parse: 'none' },
  )
  .post(
    '/upload',
    async ({ request, status }) => {
      if (mediaType(request) !== 'multipart/form-data') return status(415, '');

      try {
        const result = await summarizeUpload(request);
        return result ?? status(400, '');
      } catch {
        return status(400, '');
      }
    },
    { parse: 'none' },
  );

export default { fetch: app.fetch };
