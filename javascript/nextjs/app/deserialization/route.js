const jsonMediaType = /^(?:application\/(?:json|jsonrequest)|text\/x-json|[^/\s]+\/[^/\s]+\+json)$/i;

function mediaType(request) {
  return (request.headers.get('content-type') ?? '').split(';', 1)[0].trim().toLowerCase();
}

function summarize(body) {
  if (
    typeof body !== 'object' ||
    body === null ||
    !('items' in body) ||
    !Array.isArray(body.items) ||
    body.items.length !== 100
  )
    return null;

  let checksum = 0;
  for (const item of body.items) {
    const id = item?.id;
    if (!Number.isInteger(id) || id < 0 || id > 1000000) return null;
    checksum += id;
  }
  return { count: body.items.length, checksum };
}

export async function POST(request) {
  if (!jsonMediaType.test(mediaType(request))) return new Response(null, { status: 415 });
  if (request.nextUrl.searchParams.size !== 0) return new Response(null, { status: 400 });

  let body;
  try {
    body = await request.json();
  } catch {
    return new Response(null, { status: 400 });
  }

  const result = summarize(body);
  return result ? Response.json(result) : new Response(null, { status: 400 });
}
