import { Context, Get, Post, Hook, HttpResponse, HttpResponseOK } from '@foal/core';
import { ParseAndValidateFiles } from '@foal/storage';
import * as contract from './contract';
class Result extends HttpResponse {
  readonly statusCode: number;
  readonly statusMessage: string;
  constructor(status: number, body: unknown) {
    super(body); this.statusCode = status; this.statusMessage = String(status);
  }
}
async function result(response: Response) {
  const text = await response.text();
  const body = response.headers.get('content-type')?.includes('application/json') ? JSON.parse(text) : text;
  const output = new Result(response.status, body);
  for (const [key, value] of response.headers) output.setHeader(key, value);
  return output;
}
export class AppController {
  @Get('/') home() { return new HttpResponseOK(''); }
  @Get('/user/:id') async user(ctx: Context) { return result(contract.user(ctx.request.params.id)); }
  @Post('/user') create() { return new HttpResponseOK(''); }
  @Get('/serialization') async serialize(ctx: Context) {
    return result(contract.serialize(contract.requestFromNode(ctx.request)));
  }
  @Post('/deserialization') async deserialize(ctx: Context) {
    const body = ctx.request.body && Object.keys(ctx.request.body).length ? JSON.stringify(ctx.request.body) : undefined;
    return result(await contract.deserialize(contract.requestFromNode(ctx.request, body)));
  }
  @Post('/upload')
  @Hook((ctx: Context) => {
    const type = contract.mediaType(ctx.request.headers['content-type']);
    if (type !== 'multipart/form-data') return new Result(415, '');
  })
  @ParseAndValidateFiles({ file: { multiple: true } })
  async upload(ctx: Context) {
    const files = ctx.files.get('file').filter((file) => file.filename);
    if (files.length !== 1 || Object.hasOwn(ctx.request.body ?? {}, 'file')) return new Result(400, '');
    return result(contract.hashBytes(files[0].buffer));
  }
}
