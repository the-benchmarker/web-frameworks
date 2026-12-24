import nhttp from '@nhttp/nhttp';
import * as contract from './contract.mjs';

const app = nhttp({ bodyParser: false, env: 'production' });
app.get('/', () => contract.home());
app.get('/user/:id', (rev) => contract.user(rev.params().id));
app.post('/user', () => contract.createUser());
app.get('/serialization', (rev) => contract.serialize(rev.newRequest()));
app.post('/deserialization', (rev) => contract.deserialize(rev.newRequest()));
app.post('/upload', (rev) => contract.upload(rev.newRequest()));

export default { fetch: app.handle };
