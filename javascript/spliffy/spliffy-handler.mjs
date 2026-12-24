import { Readable } from 'node:stream';
import { STATUS_CODES } from 'node:http';
import * as contract from './contract.mjs';
export function handle(action) {
  return { streamRequestBody: true, handler: async (ctx) => {
    const { res, url, body, headers, param } = ctx;
    res.streaming = true;
    let result;
    try {
      const target = new URL(url.href ?? url.pathname ?? url.path ?? '/', 'http://localhost');
      if (!target.search && url.query) {
        for (const [key, value] of Object.entries(url.query)) {
          for (const item of Array.isArray(value) ? value : [value]) target.searchParams.append(key, String(item));
        }
      }
      const method = action === 'deserialize' || action === 'upload' || action === 'createUser' ? 'POST' : 'GET';
      const init = { method, headers };
      if (method === 'POST' && action !== 'createUser') { init.body = Readable.toWeb(body); init.duplex = 'half'; }
      result = await contract[action](action === 'user' ? param.id : new Request(target, init));
    } catch { result = new Response(null, { status: 400 }); }
    const bytes = Buffer.from(await result.arrayBuffer());
    res.writeStatus(String(result.status) + ' ' + STATUS_CODES[result.status]);
    for (const [key, value] of result.headers) res.writeHeader(key, value);
    res.end(bytes);
  } };
}
