import { App } from '@tinyhttp/app';
const app = new App();
import { home, createUser, user, serialize, deserialize, upload, nodeHandler } from './contract.mjs';

app.get('/', nodeHandler(() => home()));
app.post('/user', nodeHandler(() => createUser()));
app.get('/user/:id', nodeHandler((_req, id) => user(id)));
app.get('/serialization', nodeHandler(serialize));
app.post('/deserialization', nodeHandler(deserialize));
app.post('/upload', nodeHandler(upload));
app.listen(3000);
