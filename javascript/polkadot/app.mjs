import polkadot from 'polkadot';
import * as contract from './contract.mjs';
polkadot(async (req, res) => {
  const url = new URL(req.url, 'http://localhost');
  const match = /^\/user\/([^/]+)$/.exec(url.pathname);
  let response = new Response(null, { status: 404 });
  try {
    if (req.method === 'GET' && url.pathname === '/') response = contract.home();
    else if (req.method === 'GET' && match) response = contract.user(decodeURIComponent(match[1]));
    else if (req.method === 'POST' && url.pathname === '/user') response = contract.createUser();
    else if (req.method === 'GET' && url.pathname === '/serialization') response = contract.serialize(contract.requestFromNode(req));
    else if (req.method === 'POST' && url.pathname === '/deserialization') response = await contract.deserialize(contract.requestFromNode(req));
    else if (req.method === 'POST' && url.pathname === '/upload') response = await contract.upload(contract.requestFromNode(req));
    await contract.writeNode(res, response);
  } catch { if (!res.headersSent) res.statusCode = 400; res.end(); }
}).listen(3000);
