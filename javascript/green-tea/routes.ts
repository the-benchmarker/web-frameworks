import 'reflect-metadata';
import { createHash } from 'node:crypto';
import { createApp, Get, HttpError, isHttpError, Module, needs, param, Post, Route, Step, Transformer } from '@green-tea/core';
import type { ErrorRequest, MultipartBody, UploadedFile } from '@green-tea/core';

// The routes below take what they need from steps, and Green Tea derives the order: a handler
// asks for `summary`, `summary` needs `items`, `items` needs the request and its body.

const JSON_TYPE = /^(?:application\/(?:json|jsonrequest)|text\/x-json|[^/\s]+\/[^/\s]+\+json)$/;
const mediaType = (value: unknown) => String(value ?? '').split(';', 1)[0].trim().toLowerCase();
const queryOf = (url: string) => {
  const at = url.indexOf('?');
  return at === -1 ? '' : url.slice(at + 1);
};

// The media type each body route reads.
const ACCEPTS: Record<string, (type: string) => boolean> = {
  '/deserialization': (type) => JSON_TYPE.test(type),
  '/upload': (type) => type === 'multipart/form-data',
};
const refused = (req: ErrorRequest) =>
  req.method === 'POST' && ACCEPTS[req.url.split('?', 1)[0]]?.(mediaType(req.headers['content-type'])) === false;

// RFC 2046 section 5.1.1: the characters a multipart boundary may hold, quoted or not.
const BOUNDARY = /;\s*boundary=(?:"([^"]*)"|([^;\s]*))/i;
const BOUNDARY_CHARS = /^[\w'()+,\-./:=? ]{0,69}[\w'()+,\-./:=?]$/;
const validBoundary = (contentType: unknown) => {
  const match = BOUNDARY.exec(String(contentType ?? ''));
  return BOUNDARY_CHARS.test(match?.[1] ?? match?.[2] ?? '');
};

const empty = () => ({ status: 200, body: '' });
const fail = (status: number) => new HttpError(status);

@Step({ provides: 'seed', needs: ['req'] })
class Seed {
  run(ctx: { req: ErrorRequest }) {
    // Read from the raw query string, so a repeated or percent-encoded name is still seen.
    const pairs = queryOf(ctx.req.url).split('&');
    if (pairs.length !== 1) throw fail(400);
    const at = pairs[0].indexOf('=');
    if (at === -1) throw fail(400);
    let name: string, seed: string;
    try {
      name = decodeURIComponent(pairs[0].slice(0, at));
      seed = decodeURIComponent(pairs[0].slice(at + 1));
    } catch {
      throw fail(400);
    }
    if (name !== 'seed' || !/^[a-z]{8}$/.test(seed)) throw fail(400);
    return { seed };
  }
}

@Step({ provides: 'items', needs: ['req'] })
class Items {
  run(ctx: { req: ErrorRequest & { body: unknown } }) {
    if (refused(ctx.req)) throw fail(415);
    if (queryOf(ctx.req.url) !== '') throw fail(400);
    let doc = ctx.req.body;
    // Core parses application/json and +json itself; the two legacy aliases arrive as text.
    if (typeof doc === 'string') {
      try {
        doc = JSON.parse(doc);
      } catch {
        throw fail(400);
      }
    }
    const items = (doc as { items?: unknown } | null)?.items;
    if (!doc || typeof doc !== 'object' || Array.isArray(doc) || !Array.isArray(items) || items.length !== 100)
      throw fail(400);
    const ids = items.map((item) => (item && typeof item === 'object' && !Array.isArray(item) ? item.id : undefined));
    if (!ids.every((id) => Number.isInteger(id) && id >= 0 && id <= 1_000_000)) throw fail(400);
    return { items: ids as number[] };
  }
}

@Step({ provides: 'summary', needs: ['items'] })
class Summary {
  run(ctx: { items: number[] }) {
    let checksum = 0;
    for (const id of ctx.items) checksum += id;
    return { summary: { count: ctx.items.length, checksum } };
  }
}

@Step({ provides: 'file', needs: ['req'] })
class FilePart {
  run(ctx: { req: ErrorRequest & { body: unknown } }) {
    if (refused(ctx.req)) throw fail(415);
    if (!validBoundary(ctx.req.headers['content-type'])) throw fail(400);
    const form = ctx.req.body as MultipartBody | undefined;
    if (!form || typeof form !== 'object' || !('files' in form)) throw fail(400);
    if (form.fields.file !== undefined) throw fail(400);
    // An empty filename is an unselected file input.
    const files = ([] as UploadedFile[]).concat(form.files.file ?? []).filter((f) => f.filename !== '');
    if (files.length !== 1) throw fail(400);
    return { file: files[0] };
  }
}

@Route('/')
class Bench {
  @Get('/')
  @Transformer(empty)
  root() {}

  @Post('/user')
  @Transformer(empty)
  create() {}

  @Get('/user/:id(\\d{8})')
  user(@param('id') id: string) {
    return { id };
  }

  @Get('/serialization')
  serialization(@needs('seed') seed: string) {
    return Array.from({ length: 100 }, () => ({ seed }));
  }

  @Post('/deserialization')
  deserialization(@needs('summary') summary: { count: number; checksum: number }) {
    return summary;
  }

  @Post('/upload', { maxBodyBytes: 16 * 1024 * 1024 })
  upload(@needs('file') file: UploadedFile) {
    const { data } = file;
    return {
      first_byte: data.length ? data[0] : null,
      last_byte: data.length ? data[data.length - 1] : null,
      checksum: createHash('sha256').update(data).digest('hex'),
    };
  }
}

@Module({ mountpoint: '/', steps: [Seed, Items, Summary, FilePart], controllers: [Bench] })
class BenchModule {}

export const app = createApp({
  modules: [BenchModule],
  // Green Tea reads and parses a body before any step runs, so a malformed body of the wrong media
  // type fails parsing first. The contract wants the media type checked first: answer 415 for it.
  onError: (error, req) => {
    if (refused(req)) return { status: 415, headers: {}, body: '' };
    if (isHttpError(error)) return { status: error.status, headers: {}, body: '' };
  },
});
