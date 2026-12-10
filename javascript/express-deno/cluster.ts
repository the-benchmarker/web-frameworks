import { availableParallelism } from 'node:os';

const workerCount = availableParallelism();
for (let i = 0; i < workerCount; i++) {
  new Worker(new URL('./app.ts', import.meta.url), { type: 'module' });
}
