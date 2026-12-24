import * as contract from './contract.mjs';

Bun.serve({
  hostname: '0.0.0.0',
  port: 3000,
  reusePort: true,
  development: false,
  routes: {
    '/': { GET: () => contract.home() },
    '/user/:id': { GET: (request) => contract.user(request.params.id) },
    '/user': { POST: () => contract.createUser() },
    '/serialization': { GET: (request) => contract.serialize(request) },
    '/deserialization': { POST: (request) => contract.deserialize(request) },
    '/upload': { POST: (request) => contract.upload(request) },
  },
});
