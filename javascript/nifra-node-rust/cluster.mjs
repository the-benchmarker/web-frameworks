import { serveCluster } from '@nifrajs/node-engine/cluster';
import { createApp } from './app.mjs';

await serveCluster(createApp, { port: 3000, fallback: false, gracefulSignals: true });
