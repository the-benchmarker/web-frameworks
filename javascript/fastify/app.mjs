import fastify from 'fastify';
import { summarizeUpload } from './upload.mjs';

const jsonContentType = /^\s*(?:application\/(?:json|jsonrequest)|text\/x-json|[^/;\s]+\/[^/;\s]+\+json)\s*(?:;|$)/i;
const multipartContentType = /^\s*multipart\/form-data\s*(?:;|$)/i;

function summarize(body) {
  if (!Array.isArray(body?.items) || body.items.length !== 100) return null;

  let checksum = 0;
  for (const item of body.items) {
    const id = item?.id;
    if (!Number.isInteger(id) || id < 0 || id > 1000000) return null;
    checksum += id;
  }
  return { count: body.items.length, checksum };
}

const app = fastify();

app.removeContentTypeParser('application/json');
app.addContentTypeParser(jsonContentType, { parseAs: 'string' }, app.getDefaultJsonParser('error', 'error'));
app.addContentTypeParser([multipartContentType, 'application/x-www-form-urlencoded'], (_request, _body, done) =>
  done(),
);

app.get('/', (_request, reply) => reply.send());
app.post('/user', (_request, reply) => reply.send());

app.get('/user/:id', (request, reply) => {
  const { id } = request.params;
  if (id.length !== 8 || !/^[0-9]{8}$/.test(id)) return reply.code(400).send();
  return { id };
});

app.get('/serialization', (request, reply) => {
  const { seed } = request.query;
  if (
    Object.keys(request.query).length !== 1 ||
    typeof seed !== 'string' ||
    seed.length !== 8 ||
    !/^[a-z]{8}$/.test(seed)
  ) {
    return reply.code(400).send();
  }
  return Array.from({ length: 100 }, () => ({ seed }));
});

app.post(
  '/deserialization',
  {
    onRequest: async (request, reply) => {
      if (!jsonContentType.test(request.headers['content-type'] ?? '')) return reply.code(415).send();
      if (Object.keys(request.query).length !== 0) return reply.code(400).send();
    },
  },
  (request, reply) => {
    const result = summarize(request.body);
    if (!result) return reply.code(400).send();
    return result;
  },
);

app.post(
  '/upload',
  {
    onRequest: async (request, reply) => {
      const contentType = request.headers['content-type'] ?? '';
      if (!multipartContentType.test(contentType)) return reply.code(415).send();
      if (/;\s*boundary\s*=\s*(?:;|$)/i.test(contentType.replace(/"(?:\\.|[^"\\])*"/g, '""'))) {
        return reply.code(400).send();
      }
    },
  },
  async (request, reply) => {
    try {
      const result = await summarizeUpload(request.raw, request.headers['content-type']);
      if (result) return result;
    } catch {
      return reply.code(400).send();
    }
    return reply.code(400).send();
  },
);

await app.listen({ port: 3000, host: '0.0.0.0' });
