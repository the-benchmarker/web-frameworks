import { summarizeUpload } from '../utils/upload.mjs';

export default defineEventHandler(async (event) => {
  const contentType = getRequestHeader(event, 'content-type') ?? '';
  if (contentType.split(';', 1)[0].trim().toLowerCase() !== 'multipart/form-data') {
    throw createError({ statusCode: 415 });
  }

  try {
    const result = await summarizeUpload(event.node.req, contentType);
    if (result) return result;
  } catch {
    throw createError({ statusCode: 400 });
  }
  throw createError({ statusCode: 400 });
});
