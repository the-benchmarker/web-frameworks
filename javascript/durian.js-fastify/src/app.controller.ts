import { Controller, Get, Post, Req, Res } from '@nestjs/common';
import type { IncomingMessage, ServerResponse } from 'node:http';
import * as contract from './contract';
@Controller()
export class AppController {
  private async respond(req: any, res: any, action: 'home' | 'user' | 'createUser' | 'serialize' | 'deserialize' | 'upload') {
    try {
      const raw: IncomingMessage = req.raw ?? req;
      const result = await contract[action](action === 'user' ? req.params.id : contract.requestFromNode(raw) as never);
      if (res.raw) {
        const data = Buffer.from(await result.arrayBuffer());
        res.code(result.status); for (const [k,v] of result.headers) res.header(k,v);
        return res.send(data);
      }
      return contract.writeNode(res as ServerResponse, result);
    } catch { if (res.raw) return res.code(400).send(); res.statusCode = 400; res.end(); }
  }
  @Get('')
  home(@Req() req: any, @Res() res: any) { return this.respond(req, res, 'home'); }
  @Get('user/:id')
  user(@Req() req: any, @Res() res: any) { return this.respond(req, res, 'user'); }
  @Post('user')
  createUser(@Req() req: any, @Res() res: any) { return this.respond(req, res, 'createUser'); }
  @Get('serialization')
  serialize(@Req() req: any, @Res() res: any) { return this.respond(req, res, 'serialize'); }
  @Post('deserialization')
  deserialize(@Req() req: any, @Res() res: any) { return this.respond(req, res, 'deserialize'); }
  @Post('upload')
  upload(@Req() req: any, @Res() res: any) { return this.respond(req, res, 'upload'); }
}
