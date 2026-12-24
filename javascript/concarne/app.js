const concarne = require('pkg/concarne');
const app = concarne();
import('./contract.mjs').then((contract) => {
  async function handle(req, res, action) {
    try {
      let response;
      if (action === 'upload') {
        if (contract.mediaType(req.headers['content-type']) !== 'multipart/form-data') response = new Response(null, { status: 415 });
        else {
          const files = req.files.filter((f) => f.field === 'file' && f.filename !== '');
          response = files.length === 1 && !Object.hasOwn(req.body ?? {}, 'file')
            ? contract.hashBytes(files[0].data) : new Response(null, { status: 400 });
        }
      } else {
        const request = contract.requestFromParts(req.url ?? req.path, req.headers, req.rawBody, req.method);
        response = await contract[action](action === 'user' ? req.params.id : request);
      }
      res.status(response.status);
      for (const [key, value] of response.headers) res.set(key, value);
      res.end(await response.text());
    } catch { res.status(400).end(); }
  }
  app.get('/', (req, res) => handle(req, res, 'home'));
  app.get('/user/:id', (req, res) => handle(req, res, 'user'));
  app.post('/user', (req, res) => handle(req, res, 'createUser'));
  app.get('/serialization', (req, res) => handle(req, res, 'serialize'));
  app.post('/deserialization', (req, res) => handle(req, res, 'deserialize'));
  app.post('/upload', (req, res) => handle(req, res, 'upload'));
  app.listen(3000);
});
