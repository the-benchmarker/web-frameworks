require('total5');
const contract = import('./contract.mjs');
function handle($, action) {
  contract.then(async (c) => {
    try {
      const response = await c[action](action === 'user' ? $.params.id : c.requestFromNode($.req));
      $.res.statusCode = response.status;
      for (const [key, value] of response.headers) $.res.setHeader(key, value);
      $.res.end(Buffer.from(await response.arrayBuffer()));
    } catch { $.res.statusCode = 400; $.res.end(); }
  });
}
ROUTE('GET /', ($) => handle($, 'home'));
ROUTE('GET /user/{id}', ($) => handle($, 'user'));
ROUTE('POST /user', ($) => handle($, 'createUser'));
ROUTE('GET /serialization', ($) => handle($, 'serialize'));
ROUTE('POST /deserialization', ($) => handle($, 'deserialize'));
ROUTE('POST /upload', ($) => handle($, 'upload'));
Total.run({ port: 3000, release: true, watcher: false });
