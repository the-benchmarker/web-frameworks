import Server from '@pxe/server';
import * as contract from './contract.mjs';
const app = new Server();
app.use(async (ctx) => {
  const req = ctx.request.raw, res = ctx.response.raw;
  const url = new URL(req.url ?? '/', 'http://localhost');
  const match = /^\/user\/([^/]+)$/.exec(url.pathname);
  let result = new Response(null, { status: 404 });
  try {
    if (req.method === 'GET' && url.pathname === '/') result = contract.home();
    else if (req.method === 'GET' && match) result = contract.user(decodeURIComponent(match[1]));
    else if (req.method === 'POST' && url.pathname === '/user') result = contract.createUser();
    else if (req.method === 'GET' && url.pathname === '/serialization') result = contract.serialize(contract.requestFromNode(req));
    else if (req.method === 'POST' && url.pathname === '/deserialization') result = await contract.deserialize(contract.requestFromNode(req));
    else if (req.method === 'POST' && url.pathname === '/upload') result = await contract.upload(contract.requestFromNode(req));
    await contract.writeNode(res, result);
  } catch { if (!res.headersSent) res.statusCode = 400; res.end(); }
});
app.on('finish', (ctx) => { if (!ctx.response.raw.writableEnded) ctx.response.raw.end(); });
app.ls(3000);
