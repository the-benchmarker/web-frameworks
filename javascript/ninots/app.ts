/**
 * the-benchmarker/web-frameworks v2 contract for ninots (srdproject).
 *
 * Six routes on port 3000, no database, no compression, no request logging.
 * Contract: SCENARIO.md ("V2: six-route scenario") of the-benchmarker/web-frameworks.
 */
import type { RouteValue } from "srdproject/http";
import { createHttpState, defineRoutes, serve } from "srdproject/http";
import { createLogger } from "srdproject/log";

const ID_PATTERN = /^[0-9]{8}$/;
const SEED_PATTERN = /^[a-z]{8}$/;
const JSON_MEDIA = new Set(["application/json", "text/x-json", "application/jsonrequest"]);
// RFC 2046 section 5.1.1: boundary = 0*69<bchars> bcharsnospace
const BOUNDARY = /^[0-9A-Za-z'()+_,.\/:=? -]{0,69}[0-9A-Za-z'()+_,.\/:=?-]$/;
// RFC 9110 section 5.6.2: token for an unquoted boundary parameter
const TOKEN = /^[!#$%&'*+\-.^_`|~0-9A-Za-z]+$/;

/** @internal */
function isJsonMedia(contentType: string): boolean {
  const media = contentType.split(";", 1)[0]?.trim().toLowerCase() ?? "";
  return JSON_MEDIA.has(media) || media.endsWith("+json");
}

/** @internal */
async function deserialization(request: Request): Promise<Response> {
  if (!isJsonMedia(request.headers.get("content-type") ?? "")) {
    return new Response(null, { status: 415 });
  }
  if (new URL(request.url).search.length > 0) return new Response(null, { status: 400 });

  let body: unknown;
  try {
    body = await request.json();
  } catch {
    return new Response(null, { status: 400 });
  }
  if (typeof body !== "object" || body === null || Array.isArray(body)) {
    return new Response(null, { status: 400 });
  }
  const items = (body as { readonly items?: unknown }).items;
  if (!Array.isArray(items) || items.length !== 100) return new Response(null, { status: 400 });

  let checksum = 0;
  for (const item of items) {
    if (typeof item !== "object" || item === null || Array.isArray(item)) {
      return new Response(null, { status: 400 });
    }
    const id = (item as { readonly id?: unknown }).id;
    if (typeof id !== "number" || !Number.isInteger(id) || id < 0 || id > 1_000_000) {
      return new Response(null, { status: 400 });
    }
    checksum += id;
  }
  return Response.json({ count: items.length, checksum });
}

/** @internal */
async function upload(request: Request): Promise<Response> {
  const contentType = request.headers.get("content-type") ?? "";
  if (contentType.split(";", 1)[0]?.trim().toLowerCase() !== "multipart/form-data") {
    return new Response(null, { status: 415 });
  }
  const match = /;\s*boundary\s*=\s*(?:"([^"]*)"|([^\s;]*))(?=\s*(?:;|$))/i.exec(contentType);
  const boundary = match?.[1] ?? match?.[2] ?? "";
  if (!BOUNDARY.test(boundary) || (match?.[1] === undefined && !TOKEN.test(boundary))) {
    return new Response(null, { status: 400 });
  }

  let form: FormData;
  try {
    form = await request.formData();
  } catch {
    return new Response(null, { status: 400 });
  }
  const parts = form
    .getAll("file")
    .filter((part): part is File => part instanceof File && Boolean(part.name));
  if (parts.length !== 1) return new Response(null, { status: 400 });

  const file = parts[0]!;
  const checksum = Bun.CryptoHasher.hash("sha256", file, "hex");
  const size = file.size;
  const first = size > 0 ? new Uint8Array(await file.slice(0, 1).arrayBuffer())[0] : null;
  const last = size > 0 ? new Uint8Array(await file.slice(size - 1, size).arrayBuffer())[0] : null;
  return Response.json({ first_byte: first ?? null, last_byte: last ?? null, checksum });
}

const EMPTY_RESPONSE = new Response(null, { status: 200 });

/** Native Bun route table implementing the v2 contract. @public */
export const routes: Readonly<Record<string, RouteValue>> = {
  "/": EMPTY_RESPONSE,
  "/user": { POST: EMPTY_RESPONSE },
  "/user/:id": (request) => {
    let id: string;
    try {
      id = decodeURIComponent(request.params.id ?? "");
    } catch {
      return new Response(null, { status: 400 });
    }
    return ID_PATTERN.test(id) ? Response.json({ id }) : new Response(null, { status: 400 });
  },
  "/serialization": (request) => {
    const params = new URL(request.url).searchParams;
    const pairs = [...params.entries()];
    const seed = params.get("seed");
    if (pairs.length !== 1 || pairs[0]?.[0] !== "seed" || seed === null || !SEED_PATTERN.test(seed)) {
      return new Response(null, { status: 400 });
    }
    return Response.json(Array.from({ length: 100 }, () => ({ seed })));
  },
  "/deserialization": deserialization,
  "/upload": upload,
};

const state = await createHttpState({
  logger: createLogger({ level: "error", sink: () => {} }),
})
  .use(defineRoutes(routes))
  .freeze();

serve(state, { port: 3000, hostname: "0.0.0.0", reusePort: true });
