import Busboy from '@fastify/busboy';
import { createHash } from 'node:crypto';

export function validBoundary(contentType) {
  const boundary = /;\s*boundary\s*=\s*(?:"([^"]*)"|([^\s;]*))(?=\s*(?:;|$))/i.exec(contentType);
  const value = boundary?.[1] ?? boundary?.[2] ?? '';
  return /^[0-9A-Za-z'()+_,.\/:=? -]{0,69}[0-9A-Za-z'()+_,.\/:=?-]$/.test(value) &&
    (boundary?.[1] !== undefined || /^[!#$%&'*+\-.^_`|~0-9A-Za-z]+$/.test(value));
}

export async function summarizeUpload(source, contentType) {
  const parser = new Busboy({
    headers: { 'content-type': contentType },
    preservePath: true,
    // A filename is the discriminator. An octet-stream field can still lack one.
    isPartAFile: (_name, _type, filename) => filename !== undefined,
  });
  const hash = createHash('sha256');
  let found = false;
  let repeatedOrText = false;
  let firstByte = null;
  let lastByte = null;

  await new Promise((resolve, reject) => {
    parser.on('field', (name) => {
      if (name === 'file') repeatedOrText = true;
    });
    parser.on('file', (name, stream, filename) => {
      stream.once('error', reject);
      // An empty filename is an unselected file input.
      if (name !== 'file' || filename === '') {
        stream.resume();
        return;
      }
      if (found) {
        repeatedOrText = true;
        stream.resume();
        return;
      }
      found = true;
      stream.on('data', (chunk) => {
        if (chunk.length === 0) return;
        if (firstByte === null) firstByte = chunk[0];
        lastByte = chunk[chunk.length - 1];
        hash.update(chunk);
      });
    });
    parser.once('error', reject);
    parser.once('finish', resolve);
    source.once('error', (error) => parser.destroy(error));
    source.pipe(parser);
  });

  if (!found || repeatedOrText) return null;
  return { first_byte: firstByte, last_byte: lastByte, checksum: hash.digest('hex') };
}
