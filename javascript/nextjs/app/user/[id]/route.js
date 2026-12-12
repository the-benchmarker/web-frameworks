export const dynamic = 'force-dynamic';

export async function GET(_request, { params }) {
  const { id } = await params;
  if (id.length !== 8 || !/^[0-9]{8}$/.test(id)) return new Response(null, { status: 400 });
  return Response.json({ id });
}
