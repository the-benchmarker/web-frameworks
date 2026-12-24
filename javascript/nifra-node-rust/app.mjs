import { createHash } from 'node:crypto';
import { server, staticResponse } from '@nifrajs/core/server';

const ID = /^[0-9]{8}$/;
const SEED = /^[a-z]{8}$/;
const JSON_TYPE = /^(?:application\/(?:[^/;\s]+\+json|json|jsonrequest)|text\/x-json)$/i;
const MULTIPART_TYPE = /^multipart\/form-data$/i;
const RAW = { wire: 'raw' };

const mediaType = (header) => (header ?? '').split(';', 1)[0].trim();
const JSON_INIT = { headers: { 'content-type': 'application/json' } };
const fail = (c, code) => c.text('', code);
const json = (c, text) => c.text(text, JSON_INIT);

const BOUNDARY = /^[0-9A-Za-z'()+_,\-./:=?]{1,70}$/;
const CRLF = Buffer.from('\r\n');
const HEADER_END = Buffer.from('\r\n\r\n');
const DISPOSITION = /^content-disposition:\s*form-data\s*(;.*)$/im;
const NAME = /;\s*name="([^"]*)"/;
const FILENAME = /;\s*filename="([^"]*)"/;

// Exactly one boundary parameter, bare or quoted, from the RFC 2046 alphabet.
function boundaryOf(header) {
  const params = header.split(';').slice(1);
  let boundary = null;
  for (const param of params) {
    const eq = param.indexOf('=');
    if (eq < 0) return null;
    if (param.slice(0, eq).trim().toLowerCase() !== 'boundary') continue;
    if (boundary !== null) return null;
    const raw = param.slice(eq + 1).trim();
    boundary = raw.length > 1 && raw[0] === '"' && raw.at(-1) === '"' ? raw.slice(1, -1) : raw;
  }
  return boundary !== null && BOUNDARY.test(boundary) ? boundary : null;
}

// A Buffer over the same bytes: `Buffer.from(bytes)` would copy the whole body.
const asBuffer = (bytes) => Buffer.from(bytes.buffer, bytes.byteOffset, bytes.byteLength);

// The bytes of the one uploaded `file` part, or null when the body is malformed or holds no, or
// more than one, uploaded file. A part with an empty filename is an unselected input and is skipped.
function uploadedFile(body, boundary) {
  const open = Buffer.from(`--${boundary}`);
  const next = Buffer.from(`\r\n--${boundary}`);
  if (!body.subarray(0, open.length).equals(open)) return null;
  let at = open.length;
  let found = null;
  for (;;) {
    if (body[at] === 45 && body[at + 1] === 45) return found ?? null;
    if (!body.subarray(at, at + 2).equals(CRLF)) return null;
    const headEnd = body.indexOf(HEADER_END, at);
    if (headEnd < 0) return null;
    const head = body.toString('latin1', at + 2, headEnd + 2);
    let end = body.indexOf(next, headEnd + 4);
    while (end >= 0) {
      const after = end + next.length;
      if ((body[after] === 45 && body[after + 1] === 45) || (body[after] === 13 && body[after + 1] === 10)) break;
      end = body.indexOf(next, end + 1);
    }
    if (end < 0) return null;
    const disposition = DISPOSITION.exec(head)?.[1];
    if (disposition === undefined) return null;
    if (NAME.exec(disposition)?.[1] === 'file') {
      const filename = FILENAME.exec(disposition)?.[1];
      if (filename === undefined) return null;
      if (filename !== '') {
        if (found !== null) return null;
        found = body.subarray(headEnd + 4, end);
      }
    }
    at = end + next.length;
  }
}

export function createApp() {
  // The one route that reads a JSON body keeps only `items[].id`, each checked to be a bounded
  // integer, and never merges the parsed object into anything, so the poisoning walk adds nothing.
  return server({ protoPoisoning: 'ignore' })
    .get('/', staticResponse())
    .get('/user/:id', (c) => {
      const { id } = c.params;
      return ID.test(id) ? { id } : fail(c, 400);
    })
    .post('/user', staticResponse())
    .get('/serialization', RAW, (c) => {
      const query = c.query;
      const seed = query.size === 1 ? query.get('seed') : null;
      if (seed === null || !SEED.test(seed)) return fail(c, 400);
      const one = `{"seed":"${seed}"}`;
      return json(c, `[${(one + ',').repeat(99)}${one}]`);
    })
    .post('/deserialization', RAW, async (c) => {
      if (!JSON_TYPE.test(mediaType(c.header('content-type')))) return fail(c, 415);
      if (c.query.size !== 0) return fail(c, 400);
      let body;
      try {
        body = await c.boundedJson();
      } catch {
        return fail(c, 400);
      }
      const items = body !== null && typeof body === 'object' ? body.items : undefined;
      if (!Array.isArray(items) || items.length !== 100) return fail(c, 400);
      let checksum = 0;
      for (const item of items) {
        const id = item !== null && typeof item === 'object' ? item.id : undefined;
        if (!Number.isInteger(id) || id < 0 || id > 1000000) return fail(c, 400);
        checksum += id;
      }
      return json(c, `{"count":100,"checksum":${checksum}}`);
    })
    .post('/upload', RAW, async (c) => {
      const type = c.header('content-type') ?? '';
      if (!MULTIPART_TYPE.test(mediaType(type))) return fail(c, 415);
      const boundary = boundaryOf(type);
      if (boundary === null) return fail(c, 400);
      const file = uploadedFile(asBuffer(await c.boundedBody()), boundary);
      if (file === null) return fail(c, 400);
      const last = file.length - 1;
      const checksum = createHash('sha256').update(file).digest('hex');
      return json(
        c,
        `{"first_byte":${file.length ? file[0] : 'null'},"last_byte":${file.length ? file[last] : 'null'},"checksum":"${checksum}"}`,
      );
    });
}
