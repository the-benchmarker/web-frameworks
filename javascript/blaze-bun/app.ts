import { Blaze } from '@busy-hour/blaze';

import coreService from './services/core';
import userService from './services/user';

import { requests } from './request-context.ts';

const app = new Blaze();
app.use('*', (c, next) => requests.run(c.req.raw, () => next()));

app.import({
  autoStart: true,
  services: [coreService, userService],
});

Bun.serve({
  fetch: app.fetch,
  reusePort: true,
  port: 3000,
});
