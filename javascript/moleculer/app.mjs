import { ServiceBroker } from 'moleculer';
import HTTPServer from 'moleculer-web';
import * as contract from './contract.mjs';
const broker = new ServiceBroker({ logger: false });
const aliases = {
  'GET /': 'api.execute', 'GET /user/:id': 'api.execute', 'POST /user': 'api.execute',
  'GET /serialization': 'api.execute', 'POST /deserialization': 'api.execute', 'POST /upload': 'api.execute',
};
broker.createService({
  name: 'gateway', mixins: [HTTPServer],
  settings: { port: 3000, routes: [{
    aliases, bodyParsers: false,
    async onBeforeCall(ctx, _route, req) {
      const url = new URL(req.url, 'http://localhost');
      const match = /^\/user\/([^/]+)$/.exec(url.pathname);
      const action = req.method === 'GET'
        ? (url.pathname === '/' ? 'home' : match ? 'user' : 'serialize')
        : (url.pathname === '/user' ? 'createUser' : url.pathname === '/upload' ? 'upload' : 'deserialize');
      const response = await contract[action](action === 'user' ? decodeURIComponent(match[1]) : contract.requestFromNode(req));
      ctx.meta.$statusCode = response.status;
      ctx.meta.$responseHeaders = Object.fromEntries(response.headers);
      ctx.meta.payload = await response.text();
    },
  }] },
});
broker.createService({ name: 'api', actions: { execute(ctx) { return ctx.meta.payload; } } });
broker.start();
