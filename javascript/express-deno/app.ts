import express from 'express';
import { FetchIncomingMessage, FetchServerResponse, toFetchResponse, toReqRes } from 'fetch-to-node';
import { summarizeUpload } from './upload.mjs';

const jsonMediaType = /^(?:application\/(?:json|jsonrequest)|text\/x-json|[^/\s]+\/[^/\s]+\+json)$/i;

function mediaType(header) {
  return (header ?? '').split(';', 1)[0].trim().toLowerCase();
}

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

const app = express();

// Express replaces the request and response prototypes during dispatch. Keep
// its methods on top of the Fetch adapter's prototypes so both remain usable.
Object.setPrototypeOf(
  app.request,
  Object.create(FetchIncomingMessage.prototype, Object.getOwnPropertyDescriptors(express.request)),
);
Object.setPrototypeOf(
  app.response,
  Object.create(FetchServerResponse.prototype, Object.getOwnPropertyDescriptors(express.response)),
);

// The Fetch adapter has no socket. Expose the readable request stream so
// Express middleware can detect when the request body has finished.
Object.defineProperty(app.request, 'socket', {
  get() {
    return this;
  },
});

app.disable('etag');
app.disable('x-powered-by');

app.get('/', (_req, res) => res.end());
app.post('/user', (_req, res) => res.end());

app.get('/user/:id', (req, res) => {
  const { id } = req.params;
  if (id.length !== 8 || !/^[0-9]{8}$/.test(id)) return res.status(400).end();
  return res.json({ id });
});

app.get('/serialization', (req, res) => {
  const query = req.query;
  const { seed } = query;
  if (Object.keys(query).length !== 1 || typeof seed !== 'string' || seed.length !== 8 || !/^[a-z]{8}$/.test(seed)) {
    return res.status(400).end();
  }
  return res.json(Array.from({ length: 100 }, () => ({ seed })));
});

app.post(
  '/deserialization',
  (req, res, next) => {
    if (!jsonMediaType.test(mediaType(req.headers['content-type']))) return res.status(415).end();
    if (Object.keys(req.query).length !== 0) return res.status(400).end();
    next();
  },
  express.json({ type: () => true }),
  (req, res) => {
    const result = summarize(req.body);
    if (!result) return res.status(400).end();
    return res.json(result);
  },
);

app.post('/upload', async (req, res) => {
  const contentType = req.headers['content-type'];
  if (mediaType(contentType) !== 'multipart/form-data') return res.status(415).end();

  try {
    const result = await summarizeUpload(req, contentType);
    if (result) return res.json(result);
  } catch {
    return res.status(400).end();
  }
  return res.status(400).end();
});

app.use((error, _req, res, _next) => {
  res.status(error.status ?? 500).end();
});

// Deno serves this TypeScript source directly through its Fetch entry point.
export default {
  fetch(request: Request) {
    const { req, res } = toReqRes(request);
    const response = toFetchResponse(res);
    app(req, res);
    return response;
  },
};
