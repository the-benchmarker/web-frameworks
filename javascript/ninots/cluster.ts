import cluster from 'node:cluster';
import { availableParallelism } from 'node:os';
import { fileURLToPath } from 'node:url';

const configuredWorkers = process.env.BUN_WORKERS;
const workerCount = configuredWorkers === undefined ? availableParallelism() : Number(configuredWorkers);
if (
  (configuredWorkers !== undefined && !/^[1-9]\d*$/.test(configuredWorkers)) ||
  !Number.isSafeInteger(workerCount) ||
  workerCount < 1
) {
  throw new Error('BUN_WORKERS must be a positive integer');
}

// Every framework has its own build context, so this launcher is kept identical
// across Bun frameworks. A worker entrypoint may be passed as the first argument.
cluster.setupPrimary({ exec: fileURLToPath(new URL(process.argv[2] ?? './app.ts', import.meta.url)) });

const workers = new Set<cluster.Worker>();
let stopping = false;
let exitCode = 0;
let timeout: ReturnType<typeof setTimeout> | undefined;

function shutdown(code: number) {
  if (stopping) return;
  stopping = true;
  exitCode = code;
  if (workers.size === 0) process.exit(exitCode);

  for (const worker of workers) worker.process.kill('SIGTERM');
  timeout = setTimeout(() => {
    for (const worker of workers) worker.process.kill('SIGKILL');
  }, 5000);
}

cluster.on('exit', (worker, code, signal) => {
  workers.delete(worker);
  if (!stopping) {
    console.error(`Worker ${worker.process.pid} exited unexpectedly (code ${code}, signal ${signal})`);
    shutdown(1);
  }
  if (stopping && workers.size === 0) {
    clearTimeout(timeout);
    process.exit(exitCode);
  }
});

process.on('SIGINT', () => shutdown(0));
process.on('SIGTERM', () => shutdown(0));

for (let i = 0; i < workerCount; i++) {
  workers.add(cluster.fork());
}
