import { BlazeCreator } from '@busy-hour/blaze';
import { currentRequest } from '../request-context.ts';
import * as contract from '../contract.ts';

const find = BlazeCreator.action({
  rest: 'GET /:id',
  async handler(ctx) {
    const response = await contract.user(ctx.request.params?.id);
    ctx.response = 'body'; ctx.status = response.status;
    for (const [key, value] of response.headers) ctx.headers.set(key, value);
    return await response.text();
  },
});

const create = BlazeCreator.action({
  rest: 'POST /',
  async handler(ctx) {
    const response = await contract.createUser();
    ctx.response = 'body'; ctx.status = response.status;
    for (const [key, value] of response.headers) ctx.headers.set(key, value);
    return await response.text();
  },
});

export default BlazeCreator.service({ name: 'user', actions: { find, create } });
