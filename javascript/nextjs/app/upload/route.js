import { Readable } from 'node:stream';
import { summarizeUpload } from './upload.mjs';

export async function POST(request) {
  const contentType = request.headers.get('content-type') ?? '';
  if (contentType.split(';', 1)[0].trim().toLowerCase() !== 'multipart/form-data') {
    return new Response(null, { status: 415 });
  }
  if (!request.body) return new Response(null, { status: 400 });

  try {
    const result = await summarizeUpload(Readable.fromWeb(request.body), contentType);
    return result ? Response.json(result) : new Response(null, { status: 400 });
  } catch {
    return new Response(null, { status: 400 });
  }
}
