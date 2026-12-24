import low from 'low-http-server';
import cero from '0http';
const { router, server } = cero({ server: low() });
import { home, createUser, user, serialize, deserialize, upload, nodeHandler } from './contract.mjs';

router.on('GET', '/', nodeHandler(() => home()));
router.on('POST', '/user', nodeHandler(() => createUser()));
router.on('GET', '/user/:id', nodeHandler((_req, id) => user(id)));
router.on('GET', '/serialization', nodeHandler(serialize));
router.on('POST', '/deserialization', nodeHandler(deserialize));
router.on('POST', '/upload', nodeHandler(upload));
server.listen(3000);
