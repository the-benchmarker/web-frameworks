import {
  BadRequestException, CanActivate, Controller, ExecutionContext, Get, HttpCode,
  Injectable, Param, Post, Req, UnsupportedMediaTypeException, UploadedFiles,
  UseGuards, UseInterceptors,
} from '@nestjs/common';
import { AnyFilesInterceptor } from '@nestjs/platform-fastify/multipart';
import { createHash } from 'node:crypto';

const media = (value: string = '') => value.split(';', 1)[0].trim().toLowerCase();
const jsonType = (type: string) => /^(?:application\/(?:json|jsonrequest)|text\/x-json|[^/\s]+\/[^/\s]+\+json)$/.test(type);
const url = (req: any) => new URL(req.url, 'http://localhost');

function validBoundary(value: string) {
  const match = /;\s*boundary\s*=\s*(?:"([^"]*)"|([^;\s]+))\s*(?:;|$)/i.exec(value);
  const boundary = match?.[1] ?? match?.[2] ?? '';
  return /^[0-9A-Za-z'()+_,.\/:=? -]{1,70}$/.test(boundary) && !boundary.endsWith(' ');
}

@Injectable()
class MultipartGuard implements CanActivate {
  canActivate(context: ExecutionContext) {
    const req = context.switchToHttp().getRequest();
    const ct = req.headers['content-type'] ?? '';
    if (media(ct) !== 'multipart/form-data') throw new UnsupportedMediaTypeException();
    if (!validBoundary(ct)) throw new BadRequestException();
    return true;
  }
}

@Controller()
export class AppController {
  @Get()
  home() { return undefined; }

  @Post('/user')
  @HttpCode(200)
  create() { return undefined; }

  @Get('/user/:id')
  user(@Param('id') id: string) {
    if (id.length !== 8 || !/^[0-9]{8}$/.test(id)) throw new BadRequestException();
    return { id };
  }

  @Get('/serialization')
  serialize(@Req() req: any) {
    const entries = Array.from(url(req).searchParams.entries());
    if (entries.length !== 1 || entries[0][0] !== 'seed' ||
        entries[0][1].length !== 8 || !/^[a-z]{8}$/.test(entries[0][1])) throw new BadRequestException();
    return Array.from({ length: 100 }, () => ({ seed: entries[0][1] }));
  }

  @Post('/deserialization')
  @HttpCode(200)
  async deserialize(@Req() req: any) {
    if (!jsonType(media(req.headers['content-type']))) throw new UnsupportedMediaTypeException();
    if (url(req).search) throw new BadRequestException();
    try {
      const chunks: Buffer[] = [];
      const source = req.body && typeof req.body[Symbol.asyncIterator] === 'function' ? req.body : (req.raw ?? req);
      for await (const chunk of source) chunks.push(Buffer.from(chunk));
      const body = JSON.parse(Buffer.concat(chunks).toString('utf8'));
      if (!Array.isArray(body?.items) || body.items.length !== 100) throw new Error();
      let checksum = 0;
      for (const item of body.items) {
        if (!Number.isInteger(item?.id) || item.id < 0 || item.id > 1000000) throw new Error();
        checksum += item.id;
      }
      return { count: 100, checksum };
    } catch { throw new BadRequestException(); }
  }

  @Post('/upload')
  @HttpCode(200)
  @UseGuards(MultipartGuard)
  @UseInterceptors(AnyFilesInterceptor())
  upload(@UploadedFiles() files: any[], @Req() req: any) {
    const selected = (files ?? []).filter((file) => file.fieldname === 'file' && file.originalname !== '');
    if (selected.length !== 1 || Object.prototype.hasOwnProperty.call(req.body ?? {}, 'file')) {
      throw new BadRequestException();
    }
    const bytes: Buffer = selected[0].buffer;
    if (!Buffer.isBuffer(bytes)) throw new BadRequestException();
    return {
      first_byte: bytes.length ? bytes[0] : null,
      last_byte: bytes.length ? bytes[bytes.length - 1] : null,
      checksum: createHash('sha256').update(bytes).digest('hex'),
    };
  }
}
