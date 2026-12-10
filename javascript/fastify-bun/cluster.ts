import cluster from 'node:cluster';
import { availableParallelism } from 'node:os';

// Bun shares the HTTP port across processes launched as cluster workers.
cluster.setupPrimary({ exec: './app.ts' });

const workerCount = availableParallelism();
for (let i = 0; i < workerCount; i++) {
  cluster.fork();
}

function shutdown() {
  cluster.disconnect(() => process.exit(0));
}

process.on('SIGINT', shutdown);
process.on('SIGTERM', shutdown);
