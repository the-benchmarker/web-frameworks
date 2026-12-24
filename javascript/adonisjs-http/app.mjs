import * as contract from './contract.mjs';
import { readFile, rm } from 'node:fs/promises';
import { createServer } from 'node:http';
import { Logger } from '@adonisjs/logger';
import { Emitter } from '@adonisjs/events';
import { Encryption } from '@adonisjs/encryption';
import { Application } from '@adonisjs/application';
import { defineConfig, Server } from '@adonisjs/http-server';

const app = new Application(new URL('./', import.meta.url), {
  environment: 'web',
  importer: () => {},
});

await app.init();

const encryption = new Encryption({ secret: 'averylongrandom32charslongsecret' });

const server = new Server(app, encryption, new Emitter(app), new Logger({ enabled: false }), defineConfig({}));

server.use([() => import('./bodyparser.mjs')]);
async function respond(ctx, action) {
  let result;
  if (action === 'upload') {
    const files = ctx.request.files('file');
    try {
      const selected = files.filter((f) => f.clientName !== '');
      result = selected.length === 1 && !Object.hasOwn(ctx.request.body(), 'file') && !selected[0].hasErrors
        ? contract.hashBytes(await readFile(selected[0].tmpPath)) : new Response(null, { status: 400 });
    } catch { result = new Response(null, { status: 400 }); }
    finally { await Promise.allSettled(files.filter((f) => f.tmpPath).map((f) => rm(f.tmpPath, { force: true }))); }
  } else {
    result = await contract[action](action === 'user' ? ctx.params.id : contract.requestFromNode(ctx.request.request));
  }
  ctx.response.status(result.status);
  for (const [key, value] of result.headers) ctx.response.header(key, value);
  return ctx.response.send(await result.text());
}
server.getRouter().get('/', (ctx) => respond(ctx, 'home'));
server.getRouter().get('/user/:id', (ctx) => respond(ctx, 'user'));
server.getRouter().post('/user', (ctx) => respond(ctx, 'createUser'));
server.getRouter().get('/serialization', (ctx) => respond(ctx, 'serialize'));
server.getRouter().post('/deserialization', (ctx) => respond(ctx, 'deserialize'));
server.getRouter().post('/upload', (ctx) => respond(ctx, 'upload'));
await server.boot();

createServer(server.handle.bind(server)).listen(3000, () => {});
