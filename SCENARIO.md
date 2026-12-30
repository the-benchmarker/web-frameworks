# Benchmark scenarios

The suite has two independent HTTP contracts. V2 is the default, so each
framework's `config.yaml` can omit `specs`; no explicit `specs: v2` override is
needed. Set `specs: v1` only to select the legacy contract.
The executable contracts live in [.spec/v1](.spec/v1) and [.spec/v2](.spec/v2).

## V1: legacy routing

The original benchmark and existing UI use these three routes on port `3000`:

| Request | Successful response (HTTP 2xx) |
| --- | --- |
| `GET /` | Empty body |
| `GET /user/{id}` | The ID from the path as plain text (for example, `0` or `42`) |
| `POST /user` | Empty body |

The POST request has an empty body. The dynamic route reads the ID from the
path and returns it for each request. V1 does not require the v2 JSON response,
eight-digit ID validation, or the three additional payload routes.

## V2: six-route scenario

Implement the six core routes on port `3000` using the framework's normal routing,
parameter extraction, JSON, and multipart facilities. No database, authentication,
session, external service, or background job is needed. All requirements below
apply to v2. New implementations should also implement the [deep routes](#deep-routing)
and set top-level `deep_routing: true` in their framework config. This flag
lets existing v2 implementations migrate incrementally. All v2 implementations
must return HTTP 404 for unknown paths such as `/missing` and extra segments
such as `/user/00000042/extra`.

Performance measurements use dynamic routing, JSON serialization, JSON
deserialization, and multipart uploads. `GET /` and `POST /user` are required
for correctness but are excluded from the default v2 performance workloads.
Until every implementation uses v2, all implementations are measured on
`GET /` and `POST /user` only, the routes that v1 and v2 answer the same way
(see [Measured routes](README.md#measured-routes)).

## Runtime requirements

Every implementation must satisfy these requirements during measurement:

- Disable application and HTTP server logging, including access and error logs.
- Serve plain HTTP on port `3000`. Disable TLS and redirects to HTTPS.
- Disable response compression. Do not send a `Content-Encoding` header
- Send one `Date` header with the current time on every successful response,
  as HTTP requires of a server with a clock ([RFC 9110, section 6.6.1](https://www.rfc-editor.org/rfc/rfc9110#section-6.6.1)).
  Removing it makes the response smaller and cheaper than the ones it is
  compared with.
- Compute data-dependent responses from each request.

## Response and request conventions

- Successful requests return exactly HTTP `200`. The two empty responses have
  a zero-length body; an empty JSON object or JSON string is not equivalent.
- JSON responses use `Content-Type: application/json`, optionally with
  `charset=utf-8`. Return only the fields shown for each route.
- Invalid inputs return the status specified below. Error response bodies and
  their media types are not prescribed, but they must remain uncompressed.
- Both JSON deserialization and multipart uploads must accept bodies sent with
  `Content-Length` or HTTP/1.1 chunked transfer encoding. A missing
  `Content-Length` on a chunked request does not mean the body is empty.
- Request-size limits must accommodate the load payloads documented below,
  including multipart framing. Fixture sizes are not maximum accepted sizes;
  this scenario does not prescribe a universal request-size limit.

## Routes at a glance

The IDs, seeds, and fixture responses in this table are examples. Valid requests
with other inputs must produce the corresponding results.

| Request | HTTP 200 response |
| --- | --- |
| `GET /` | Empty body |
| `GET /user/00000042` | `{"id":"00000042"}` |
| `POST /user` | Empty body |
| `GET /serialization?seed=abcdefgh` | An array of 100 `{"seed":"abcdefgh"}` objects |
| `POST /deserialization` | `{"count":100,"checksum":4950}` for the shared JSON fixture |
| `POST /upload` | `{"first_byte":97,"last_byte":100,"checksum":"..."}` for the shared upload fixture |

## 1. Static routing

`GET /` returns an empty body with HTTP `200`.

## 2. Dynamic routing

`GET /user/{id}` reads the decoded route parameter and returns a JSON object
containing only `id`. For example, `/user/00000042` returns
`{"id":"00000042"}`.

Require an eight-character string of ASCII digits (`0` through `9`), including
`00000000`. IDs do not have to represent strictly positive numbers. Keep the ID
as a string so leading zeros survive. Decode percent-encoded path characters before
validation: `/user/%30%30%30%30%30%30%34%32` has ID `00000042`.

Reject invalid IDs with `400`, or `404` if routing rejects the path. Read the ID
from the route parameters; query parameters cannot replace it.

### Deep routing

Register two GET routes with the same structure using the framework's router.
The fully static route takes precedence even though it also fits the capture
pattern. See [Go net/http](go/nethttp/main.go) for an implementation.

| Path | HTTP 200 response |
| --- | --- |
| `/api/v2/organizations/current/projects/active/releases/latest/builds/summary` | Empty body |
| `/api/v2/organizations/{org}/projects/active/releases/{release}/builds/summary` | JSON with only `org` and `release`, for example `{"org":"00000042","release":"00000007"}` |

Apply the same decoding, eight-digit validation and query isolation as for
`/user/{id}` to each capture. Replacing the final `summary` with `history` on
either path or appending `/extra` must return 404. Use the normal router miss
handling. The error body is unspecified. The [executable examples](.spec/v2/deep_routing.feature)
cover precedence, independent captures and late misses.

## 3. Method dispatch

`POST /user` with an empty request body returns an empty body with HTTP `200`.

## 4. JSON serialization

`GET /serialization?seed=abcdefgh` returns a JSON array of exactly 100 objects,
each containing only `{"seed":"abcdefgh"}`. Build and serialize the array on
every request; no fixture is needed.

Accept one query parameter named `seed`, containing exactly eight lowercase
ASCII letters. Missing, invalid, array/object, or extra query parameters return
`400`. A repeated `seed` is handled the way the framework handles repeated
names: do not parse the raw query string only to detect it.

## 5. JSON deserialization

`POST /deserialization` accepts JSON request bodies and no query parameters.
Accept all standard JSON media types: `application/json` and media types using
the `+json` structured syntax suffix, such as `application/problem+json`.
Also accept the legacy JSON aliases `text/x-json` and `application/jsonrequest`.
Accept `application/json; charset=utf-8` as well. These media types all use the
same benchmark body schema below. A missing or
unsupported `Content-Type` returns `415`, even if `Accept: application/json`
is present: `Accept` describes the desired response, not the request body.
Check the media type before parsing the body, so malformed bodies with an
unsupported media type also return `415`.

Parse the supplied body as a JSON object containing an `items` array of exactly
100 objects.
Each item must contain a numeric, integral `id` between `0` and `1000000`, inclusive.
Both `2` and `2.0` are valid; strings, booleans, null, and fractional values are not.
Other fields in the object and its items may be ignored.

Return only `count` (the item count) and `checksum` (the sum of all IDs). For the shared
[deserialization.json](deserialization.json) request body, return:

```json
{"count":100,"checksum":4950}
```

Query parameters, malformed JSON, missing fields, invalid items, and incorrect
array lengths return `400`. An empty body or a top-level array, scalar, or null
also returns `400`. No seed is required or accepted in the query.

## 6. Multipart upload

`POST /upload` accepts `Content-Type: multipart/form-data; boundary=...`.
A missing or unsupported media type returns `415`. A multipart media type
with a missing or invalid boundary, or a malformed multipart body that holds no
complete file, returns `400`.
Check the media type before parsing the body; an unsupported media type still
returns `415` when its body is malformed.
Accept different valid boundaries; do not hard-code the fixture's boundary.

Require an uploaded file named `file`, and read it through the framework's
normal uploaded-file API. Other form fields may be ignored; no seed is required.
A query parameter or text field cannot supply the file. A missing file returns
`400`. The uploaded filename and file media type may differ from those of the
fixture.

Parts with `filename=""` represent unselected file inputs. If no file is
selected, return `400`. A zero-byte file with a nonempty filename is an uploaded
file and must be accepted.

These cases are handled the way the framework handles them, and the
specifications do not test them. Do not write a multipart parser only to detect
them:

- more than one part named `file`, including a text field or an unselected input
  next to the uploaded file;
- an incomplete part after a complete file.

Read the first and last file bytes as unsigned integers from `0` to `255` and
compute a lowercase SHA-256 digest of every uploaded byte. Hash only the file
contents, excluding multipart headers and boundaries. Return only `first_byte`,
`last_byte`, and `checksum`. For the shared [upload.bin](upload.bin) file, return:

```json
{"first_byte":97,"last_byte":100,"checksum":"1f91053dcf43206eb082c0962785d35d86d4f629345f8bff25be7394416db908"}
```

For an empty file, both byte samples are `null` and the checksum is the SHA-256
of an empty byte string. Clean up temporary upload files after each request,
including validation and parsing failures.

## Load payloads

The shared fixtures provide correctness examples. Measurement uses the following
payloads, whose contents vary between requests:

- JSON deserialization: the shared fixture is 10,332 bytes. The
  [load script](.load_scripts/deserialization.lua) expands every ID to six digits
  and replaces the first five IDs with values from a per-request token. The
  resulting request body is 10,742 bytes and still contains exactly 100 items.
  Compute the checksum from the supplied IDs, not the fixture's example sum.
- Multipart upload: the shared file is 4,096 bytes. The
  [load script](.load_scripts/upload.lua) repeats it 64 times to create a
  262,144-byte (256 KiB) file and replaces its first 30 bytes with a per-request
  token. The HTTP request body is larger because it includes multipart headers
  and boundaries. Request-size limits must accommodate the file plus this
  framing. Compute byte samples and the digest from the uploaded contents.

These sizes describe the current load scripts; they are not maximum accepted
request sizes.
