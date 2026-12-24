import { inject } from '@loopback/core';
import { get, post, param, RestBindings } from '@loopback/rest';
import type { IncomingMessage, ServerResponse } from 'node:http';
import * as contract from './contract';
export class AppController {
  constructor(
    @inject(RestBindings.Http.REQUEST) private readonly req: IncomingMessage,
    @inject(RestBindings.Http.RESPONSE) private readonly res: ServerResponse,
  ) {}
  private async respond(action: 'home' | 'user' | 'createUser' | 'serialize' | 'deserialize' | 'upload', id?: string) {
    try {
      const result = action === 'user' ? contract.user(id) : await contract[action](contract.requestFromNode(this.req));
      await contract.writeNode(this.res, result);
    } catch { if (!this.res.headersSent) { this.res.statusCode = 400; this.res.end(); } }
  }
  @get('/')
  home() { return this.respond('home'); }
  @get('/user/{id}')
  user(@param.path.string('id') id: string) { return this.respond('user', id); }
  @post('/user')
  createUser() { return this.respond('createUser'); }
  @get('/serialization')
  serialize() { return this.respond('serialize'); }
  @post('/deserialization')
  deserialize() { return this.respond('deserialize'); }
  @post('/upload')
  upload() { return this.respond('upload'); }
}
