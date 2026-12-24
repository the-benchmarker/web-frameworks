import express from 'ultimate-express';
import multer from 'multer';
import { createHash } from 'node:crypto';
import * as contract from './contract.mjs';

const app = express();
app.set('etag', false);
app.set('x-powered-by', false);
const upload = multer().any();
app.get('/', contract.nodeHandler(() => contract.home()));
app.get('/user/:id', contract.nodeHandler((_req, id) => contract.user(id)));
app.post('/user', contract.nodeHandler(() => contract.createUser()));
app.get('/serialization', contract.nodeHandler(contract.serialize));
app.post('/deserialization', contract.nodeHandler(contract.deserialize));
app.post('/upload', (req, res, next) => {
  const ct = req.headers['content-type'] ?? '';
  if (ct.split(';', 1)[0].trim().toLowerCase() !== 'multipart/form-data') return res.status(415).end();
  upload(req, res, (error) => {
    if (error) return res.status(400).end();
    const files = (req.files ?? []).filter((f) => f.fieldname === 'file' && f.originalname !== '');
    if (files.length !== 1 || Object.hasOwn(req.body ?? {}, 'file')) return res.status(400).end();
    const bytes = files[0].buffer;
    return res.json({
      first_byte: bytes.length ? bytes[0] : null,
      last_byte: bytes.length ? bytes[bytes.length - 1] : null,
      checksum: createHash('sha256').update(bytes).digest('hex'),
    });
  });
});
app.use((error, _req, res, _next) => res.status(error.status ?? 400).end());
app.listen(3000);
