export const dynamic = 'force-dynamic';

export function GET(request) {
  const query = request.nextUrl.searchParams;
  const seed = query.get('seed');
  if (query.size !== 1 || seed === null || seed.length !== 8 || !/^[a-z]{8}$/.test(seed)) {
    return new Response(null, { status: 400 });
  }
  return Response.json(Array.from({ length: 100 }, () => ({ seed })));
}
