import { serveBun } from '@green-tea/core/bun';
import { app } from './routes.ts';

// reusePort lets every worker of cluster.ts bind port 3000. serveBun passes its options on to Bun.serve.
await serveBun(app, { port: 3000, reusePort: true } as Parameters<typeof serveBun>[1]);
