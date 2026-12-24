const jsonMediaType = /^(?:application\/(?:json|jsonrequest)|text\/x-json|[^/\s]+\/[^/\s]+\+json)$/i;

export default defineEventHandler(async (event) => {
  const type = (getRequestHeader(event, 'content-type') ?? '').split(';', 1)[0].trim();
  if (!jsonMediaType.test(type)) throw createError({ statusCode: 415 });
  if (getRequestURL(event).searchParams.size !== 0) throw createError({ statusCode: 400 });

  let body: unknown;
  try {
    body = await toWebRequest(event).json();
  } catch {
    throw createError({ statusCode: 400 });
  }
  if (
    typeof body !== 'object' ||
    body === null ||
    !('items' in body) ||
    !Array.isArray(body.items) ||
    body.items.length !== 100
  ) {
    throw createError({ statusCode: 400 });
  }

  let checksum = 0;
  const items: unknown[] = body.items;
  for (const item of items) {
    const id = typeof item === 'object' && item !== null && 'id' in item ? item.id : undefined;
    if (typeof id !== 'number' || !Number.isInteger(id) || id < 0 || id > 1000000) {
      throw createError({ statusCode: 400 });
    }
    checksum += id;
  }
  return { count: items.length, checksum };
});
