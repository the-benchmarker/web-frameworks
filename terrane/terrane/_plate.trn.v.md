# web_frameworks

Z3-verified Terrane HTTP/1.1 server implementing the complete 6-route
`the-benchmarker/web-frameworks` v2 specification on port `3000`:
- `GET /` (static empty `200`)
- `GET /user/{id}` (percent-decoded 8-digit ID validation)
- `POST /user` (method dispatch empty `200`)
- `GET /serialization?seed=<8-lower>` (strict query validation + dynamic 100-item JSON array)
- `POST /deserialization` (strict `415` media-type check + 100-item integral ID checksum)
- `POST /upload` (strict `415`/`400` multipart upload parsing + first/last byte + SHA-256 hex)

## Permissions
- Only: `alloc, async, clock, fs, io, net, rng`

## Dependencies
- `std` (allow: `alloc, async, clock, fs, io, net`)
- `ext/http` (allow: `alloc, async, clock, fs, io, net, rng`)

## Entrypoint
- `main`

## Limits
- Wasm size: <= 192 KB
- Max fn params: <= 12
- Max fn branches: <= 60
- Max loop depth: <= 4
- Max fn lines: <= 150
- Max file lines: <= 500
- Overflow: checked
