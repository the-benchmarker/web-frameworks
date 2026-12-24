import { BlazeCreator } from '@busy-hour/blaze';
import { currentRequest } from '../request-context.mjs';
import * as contract from '../contract.mjs';

const list = BlazeCreator.action({
  rest: 'GET /',
  async handler(ctx) {
    const response = await contract.home();
    ctx.response = 'body'; ctx.status = response.status;
    for (const [key, value] of response.headers) ctx.headers.set(key, value);
    return await response.text();
  },
});

const serialize = BlazeCreator.action({
  rest: 'GET /serialization',
  async handler(ctx) {
    const response = await contract.serialize(currentRequest());
    ctx.response = 'body'; ctx.status = response.status;
    for (const [key, value] of response.headers) ctx.headers.set(key, value);
    return await response.text();
  },
});

const deserialize = BlazeCreator.action({
  rest: 'POST /deserialization',
  async handler(ctx) {
    const response = await contract.deserialize(currentRequest());
    ctx.response = 'body'; ctx.status = response.status;
    for (const [key, value] of response.headers) ctx.headers.set(key, value);
    return await response.text();
  },
});

const upload = BlazeCreator.action({
  rest: 'POST /upload',
  async handler(ctx) {
    const response = await contract.upload(currentRequest());
    ctx.response = 'body'; ctx.status = response.status;
    for (const [key, value] of response.headers) ctx.headers.set(key, value);
    return await response.text();
  },
});

export default BlazeCreator.service({ name: '', actions: { list, serialize, deserialize, upload } });
