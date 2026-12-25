# web_frameworks/main

Multi-core `SO_REUSEPORT` / `epoll` / `kqueue` / `io_uring` HTTP/1.1 server entrypoint for
`the-benchmarker/web-frameworks` v2 (listening on `0.0.0.0:3000`, configurable via `--port` or
`PORT`, `--workers`, and `--uring`). Built directly on `ext/http/app::serve_app`, dispatching all
6 v2 routes to the Z3-verified `web_frameworks/core` module with zero-copy `Request` slices,
reusable per-worker `JsonBuilder` buffers, lazy `4 MiB` large-body handling for `POST /upload`,
and automatic per-request `arena_scope` reclamation.

## Permissions
- Only: `alloc, async, clock, fs, io, net, rng`

## Dependencies
- `std/core` (allow: `pure`)
- `std/cli` (allow: `alloc`)
- `std/io` (allow: `alloc, io`)
- `std/json` (allow: `alloc`)
- `ext/http` (allow: `alloc, async, clock, fs, io, net, rng`)

## Limits
- Wasm size: <= 192 KB
- Max fn params: <= 10
- Max fn branches: <= 35
- Max loop depth: <= 4
- Max fn lines: <= 150
- Max file lines: <= 500
- Overflow: checked

## Behavior

### `main(argv: bytes) -> int`
Starts the multi-core HTTP/1.1 benchmark server on `0.0.0.0:3000` (or `--port <N>` / `$PORT`,
`--workers <N>`, `--uring`), serving the complete 6-route `web-frameworks` v2 contract until
signaled.
- Unchecked: `long-running multi-core HTTP/1.1 benchmark server entrypoint`
