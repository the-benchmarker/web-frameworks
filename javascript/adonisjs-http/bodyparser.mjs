import { defineConfig } from '@adonisjs/bodyparser';
import { BodyParserMiddleware } from '@adonisjs/bodyparser/bodyparser_middleware';
import { mediaType } from './contract.mjs';
const parser = new BodyParserMiddleware(defineConfig({ multipart: { autoProcess: true } }));
export default class UploadParser {
  async handle(ctx, next) {
    if (ctx.request.url() !== '/upload') return next();
    if (mediaType(ctx.request.header('content-type')) !== 'multipart/form-data') return ctx.response.status(415).send('');
    return parser.handle(ctx, next);
  }
}
