import { user } from '../../../contract.mjs';
export const dynamic = 'force-dynamic';
export async function GET(_request, { params }) {
  return user((await params).id);
}
