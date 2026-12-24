import { Blaze } from '@busy-hour/blaze';

import coreService from './services/core.js';
import userService from './services/user.js';

import { requests } from './request-context.mjs';

const app = new Blaze();
app.use('*', (c, next) => requests.run(c.req.raw, () => next()));

app.import({
  autoStart: true,
  services: [coreService, userService],
});

app.serve(3000);
