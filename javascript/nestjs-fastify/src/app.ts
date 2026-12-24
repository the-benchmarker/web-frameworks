import { NestFactory } from '@nestjs/core';
import { FastifyAdapter, NestFastifyApplication } from '@nestjs/platform-fastify';
import { AppModule } from './app.module';

async function bootstrap() {
  const adapter = new FastifyAdapter();
  const server = adapter.getInstance();
  server.removeAllContentTypeParsers();
  server.addContentTypeParser('*', (_request, payload, done) => done(null, payload));
  const app = await NestFactory.create<NestFastifyApplication>(
    AppModule, adapter, { logger: false, bodyParser: false },
  );
  await app.listen(3000, '0.0.0.0');
}
bootstrap();
