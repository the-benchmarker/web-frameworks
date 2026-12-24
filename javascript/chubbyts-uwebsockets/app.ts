import { createApplication } from '@chubbyts/chubbyts-framework/application';
import { createErrorMiddleware } from '@chubbyts/chubbyts-framework/middleware/error-middleware';
import { createRouteMatcherMiddleware } from '@chubbyts/chubbyts-framework/middleware/route-matcher-middleware';
import { createGetRoute, createPostRoute } from '@chubbyts/chubbyts-framework/router/route';
import { createRoutesByName } from '@chubbyts/chubbyts-framework/router/routes-by-name';
import { createPathToRegexpMatch } from '@chubbyts/chubbyts-framework-router-path-to-regexp/path-to-regexp-router';
import {
  createResponseFactory,
  createServerRequestFactory,
  createStreamFactory,
  createUriFactory,
} from '@chubbyts/chubbyts-http/message-factory';
import { createServerRequestHelpers } from '@chubbyts/chubbyts-http/message-helper';
import type { Response, ServerRequest } from '@chubbyts/chubbyts-http-types/message';
import type { HttpRequest, HttpResponse } from 'uWebSockets.js';
import { App } from 'uWebSockets.js';
import {
  createResponseToUWebSocketsResponseEmitter,
  createUWebSocketsRequestToServerRequestFactory,
} from '@chubbyts/chubbyts-http-uwebsockets/uwebsockets';

const bodyFactory = createStreamFactory();
const responseFactory = createResponseFactory(bodyFactory);

import * as contract from './contract';
import { Readable } from 'node:stream';

function asRequest(request: ServerRequest): Request {
  const headers = new Headers();
  for (const [key, values] of Object.entries(request.headers)) for (const value of values) headers.append(key, value);
  const init: RequestInit & { duplex?: 'half' } = { method: request.method, headers };
  if (request.method !== 'GET' && request.method !== 'HEAD') {
    init.body = Readable.toWeb(Readable.from(request.body)) as ReadableStream<Uint8Array>;
    init.duplex = 'half';
  }
  return new Request('http://localhost' + request.uri.path + (request.uri.query ? '?' + request.uri.query : ''), init);
}
async function respond(request: ServerRequest, action: 'home' | 'user' | 'createUser' | 'serialize' | 'deserialize' | 'upload'): Promise<Response> {
  const result = action === 'user' ? contract.user(request.attributes.id) : await contract[action](asRequest(request));
  const headers: Record<string, string[]> = {};
  for (const [key, value] of result.headers) headers[key] = [value];
  return { ...responseFactory(result.status), headers, body: bodyFactory(await result.text()) };
}
const app = createApplication([
  createErrorMiddleware(responseFactory, bodyFactory, true),
  createRouteMatcherMiddleware(createPathToRegexpMatch(createRoutesByName([
    createGetRoute({ path: '/', name: 'home', handler: (request: ServerRequest) => respond(request, 'home') }),
    createGetRoute({ path: '/user/:id', name: 'user', handler: (request: ServerRequest) => respond(request, 'user') }),
    createPostRoute({ path: '/user', name: 'createUser', handler: (request: ServerRequest) => respond(request, 'createUser') }),
    createGetRoute({ path: '/serialization', name: 'serialize', handler: (request: ServerRequest) => respond(request, 'serialize') }),
    createPostRoute({ path: '/deserialization', name: 'deserialize', handler: (request: ServerRequest) => respond(request, 'deserialize') }),
    createPostRoute({ path: '/upload', name: 'upload', handler: (request: ServerRequest) => respond(request, 'upload') }),
  ]))),
]);

const uWebSocketsRequestToServerRequestFactory = createUWebSocketsRequestToServerRequestFactory(
  createUriFactory(),
  createServerRequestFactory(),
  createServerRequestHelpers(),
);
const responseToUWebSocketsResponseEmitter = createResponseToUWebSocketsResponseEmitter();

const host = '0.0.0.0';
const port = 3000;

App()
  .any('/*', async (res: HttpResponse, req: HttpRequest) => {
    responseToUWebSocketsResponseEmitter(await app(uWebSocketsRequestToServerRequestFactory(req, res)), res);
  })
  .listen(host, port, () => {});
