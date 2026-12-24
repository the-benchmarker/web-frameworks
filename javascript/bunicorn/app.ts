import { Router, BunicornApp } from '@bunicorn/server';
import * as contract from './contract.ts';
const app = new BunicornApp();
const router = new Router();
app.addRoutes([
  router.get('/', () => contract.home()),
  router.get('/user/:id', (ctx) => contract.user(ctx.params.id)),
  router.post('/user', () => contract.createUser()),
  router.get('/serialization', (ctx) => contract.serialize(ctx.req)),
  router.post('/deserialization', (ctx) => contract.deserialize(ctx.req)),
  router.post('/upload', (ctx) => contract.upload(ctx.req)),
]);
Bun.serve({ fetch: (req) => app.handleRequest(req), port: 3000, reusePort: true });
