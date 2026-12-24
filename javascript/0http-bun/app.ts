import http from '0http-bun';
import * as contract from './contract.mjs';

const { router } = http();
router.get('/', () => contract.home());
router.get('/user/:id', (req) => contract.user(req.params.id));
router.post('/user', () => contract.createUser());
router.get('/serialization', (req) => contract.serialize(req));
router.post('/deserialization', (req) => contract.deserialize(req));
router.post('/upload', (req) => contract.upload(req));

Bun.serve({ port: 3000, reusePort: true, fetch: router.fetch });
