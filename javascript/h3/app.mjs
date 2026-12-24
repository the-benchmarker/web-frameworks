import { createServer } from 'node:http';
import { createApp, eventHandler, toNodeListener, createRouter } from 'h3';
import * as contract from './contract.mjs';

const router = createRouter()
  .get('/', eventHandler(() => contract.home()))
  .get('/user/:id', eventHandler((event) => contract.user(event.context.params.id)))
  .post('/user', eventHandler(() => contract.createUser()))
  .get('/serialization', eventHandler((event) => contract.serialize(event.req)))
  .post('/deserialization', eventHandler((event) => contract.deserialize(event.req)))
  .post('/upload', eventHandler((event) => contract.upload(event.req)));

createServer(toNodeListener(createApp().use(router))).listen(3000);
