import Busboy from 'busboy';
import { createHash } from 'node:crypto';

export async function summarizeUpload(source, contentType) {
  const parser = Busboy({ headers: { 'content-type': contentType } });
  const hash = createHash('sha256');
  let found = false;
  let repeatedOrText = false;
  let firstByte = null;
  let lastByte = null;

  await new Promise((resolve, reject) => {
    parser.on('field', (name) => {
      if (name === 'file') repeatedOrText = true;
    });
    parser.on('file', (name, stream, { filename }) => {
      stream.once('error', reject);
      // Busboy omits the name for an unselected file input.
      if (name !== 'file' || !filename) {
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
