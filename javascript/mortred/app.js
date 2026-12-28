import mortred, { HttpError } from 'mortred'
import { clusterize } from 'mortred/cluster'

const quiet = { error() {}, warn() {}, info() {} }

const workers = Number(process.env.WORKERS) || navigator.hardwareConcurrency

// The primary only supervises (restarts crashed workers, graceful shutdown).
// Each worker builds its own app and shares port 3000 via SO_REUSEPORT.
clusterize(() => {
  const app = mortred({
    env: 'production',
    caseSensitive: true,
    logger: quiet, // no application or server logging
    onError() {}, // replaces the built-in 5xx log line
    maxRequestBodySize: '64mb',
  })

  const ID_RE = /^[0-9]{8}$/
  const SEED_RE = /^[a-z]{8}$/

  // Bodies up to 16 MiB: far above the 10,742-byte JSON and ~256 KiB upload load payloads.
  const BODY_LIMIT = '16mb'

  const JSON_ALIASES = new Set(['application/json', 'text/x-json', 'application/jsonrequest'])

  const mediaType = (req) => (req.raw.headers.get('content-type') ?? '').split(';', 1)[0].trim().toLowerCase()

  const isJsonType = (type) => JSON_ALIASES.has(type) || (type.endsWith('+json') && type.length > 5)

  // 415 is decided from Content-Type alone, before any body parsing.
  const requireJson = (req, res, next) => {
    if (!isJsonType(mediaType(req))) throw new HttpError(415, 'Unsupported Media Type')
    return next()
  }

  const requireMultipart = (req, res, next) => {
    if (mediaType(req) !== 'multipart/form-data') throw new HttpError(415, 'Unsupported Media Type')
    return next()
  }

  const parseJson = mortred.json({ type: ['json', 'text/x-json', 'application/jsonrequest'], limit: BODY_LIMIT })

  const parseMultipart = mortred.multipart({
    limit: BODY_LIMIT,
    maxFileSize: BODY_LIMIT,
    maxFiles: Infinity, // repeated `file` parts must reach the 400 check, not a 413 limit
    maxFields: Infinity,
    maxFieldSize: BODY_LIMIT,
  })

  // 1. Static routing
  app.get('/', (req, res) => res.send())

  // 2. Dynamic routing
  app.get('/user/:id', (req, res) => {
    const id = req.params.id
    if (typeof id !== 'string' || !ID_RE.test(id)) throw new HttpError(400, 'Invalid id')
    res.json({ id })
  })

  // GET /user and GET /user/ have no ID: routing rejects them (404, not 405).
  app.get('/user', () => { throw new HttpError(404, 'Not Found') })

  // 3. Method dispatch
  app.post('/user', (req, res) => res.send())

  // 4. JSON serialization
  app.get('/serialization', (req, res) => {
    const query = req.query // repeated names (even percent-encoded ones) become arrays
    const keys = Object.keys(query)
    const seed = query.seed
    if (keys.length !== 1 || keys[0] !== 'seed' || typeof seed !== 'string' || !SEED_RE.test(seed)) {
      throw new HttpError(400, 'Invalid seed')
    }
    const items = new Array(100)
    for (let i = 0; i < 100; i++) items[i] = { seed }
    res.json(items)
  })

  // 5. JSON deserialization
  app.post('/deserialization', requireJson, parseJson, (req, res) => {
    const url = req.originalUrl
    const mark = url.indexOf('?')
    if (mark !== -1 && mark < url.length - 1) throw new HttpError(400, 'Query parameters are not accepted')

    const body = req.body
    if (body === null || typeof body !== 'object' || Array.isArray(body)) throw new HttpError(400, 'Expected a JSON object')
    const items = body.items
    if (!Array.isArray(items) || items.length !== 100) throw new HttpError(400, 'items must have exactly 100 entries')

    let checksum = 0
    for (let i = 0; i < 100; i++) {
      const item = items[i]
      if (item === null || typeof item !== 'object' || Array.isArray(item)) throw new HttpError(400, 'Invalid item')
      const id = item.id
      if (typeof id !== 'number' || !Number.isInteger(id) || id < 0 || id > 1000000) throw new HttpError(400, 'Invalid id')
      checksum += id
    }
    res.json({ count: 100, checksum })
  })

  // 6. Multipart upload
  app.post('/upload', requireMultipart, parseMultipart, async (req, res) => {
    // Unselected file inputs (filename="") may be ignored, including when counting.
    const files = (req.files ?? []).filter((f) => f.fieldName === 'file' && f.originalName !== '')
    if (files.length !== 1) throw new HttpError(400, 'Exactly one file part named "file" is required')

    const bytes = await files[0].bytes()
    const length = bytes.length
    const checksum = new Bun.CryptoHasher('sha256').update(bytes).digest('hex')
    res.json({
      first_byte: length === 0 ? null : bytes[0],
      last_byte: length === 0 ? null : bytes[length - 1],
      checksum,
    })
  })

  app.listen({ port: 3000 })
}, { workers, logger: quiet })