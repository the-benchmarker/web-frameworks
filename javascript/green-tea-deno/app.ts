import { app } from './routes.ts';

// Boot before serving, so a failing provider stops startup instead of answering 500.
await app.boot();

export default { fetch: (request: Request) => app.fetch(request) };
