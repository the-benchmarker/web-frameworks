import restify from 'restify';
import { readFile, unlink } from 'node:fs/promises';
import { createHash } from 'node:crypto';
import * as contract from './contract.mjs';

const server = restify.createServer();
server.get('/', contract.nodeHandler(() => contract.home()));
server.get('/user/:id', contract.nodeHandler((_req, id) => contract.user(id)));
server.post('/user', contract.nodeHandler(() => contract.createUser()));
server.get('/serialization', contract.nodeHandler(contract.serialize));
server.post('/deserialization', contract.nodeHandler(contract.deserialize));

const parseFiles = restify.plugins.bodyParser({ mapParams: false, multiples: true });
server.post('/upload', (req, res, next) => {
  const type = (req.headers['content-type'] ?? '').split(';', 1)[0].trim().toLowerCase();
  if (type !== 'multipart/form-data') { res.statusCode = 415; res.end(); return; }
  next();
}, parseFiles, async (req, res) => {
  const all = Object.values(req.files ?? {}).flat();
  try {
    const files = [req.files?.file ?? []].flat().filter((file) => (file.originalFilename ?? file.name ?? '') !== '');
    if (files.length !== 1 || Object.hasOwn(req.body ?? {}, 'file')) {
      res.statusCode = 400; res.end(); return;
    }
    const file = files[0];
    const bytes = await readFile(file.filepath ?? file.path);
    res.send(200, {
      first_byte: bytes.length ? bytes[0] : null,
      last_byte: bytes.length ? bytes[bytes.length - 1] : null,
      checksum: createHash('sha256').update(bytes).digest('hex'),
    });
  } catch {
    res.statusCode = 400; res.end();
  } finally {
    await Promise.all(all.map((file) => file.filepath ?? file.path).filter(Boolean).map((path) => unlink(path).catch(() => {})));
  }
});
server.listen(3000);
