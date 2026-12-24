import muneem from 'muneem';
import * as contract from './contract.mjs';
const app = muneem();
function handle(action) {
  return async (req, res) => {
    try {
      const result = await action(contract.requestFromNode(req.stream), req.params?.id);
      res.status(result.status);
      for (const [key, value] of result.headers) res.setHeader(key, value);
      res.write(Buffer.from(await result.arrayBuffer())); res.end();
    } catch { res.status(400).end(); }
  };
}
app.get('/', handle(contract.home));
app.get('/user/:id', handle(contract.user));
app.post('/user', handle(contract.createUser));
app.get('/serialization', handle(contract.serialize));
app.post('/deserialization', handle(contract.deserialize));
app.post('/upload', handle(contract.upload));
app.start(3000);
