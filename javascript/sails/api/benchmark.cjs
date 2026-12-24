const { readFile, rm } = require('node:fs/promises');
const os = require('node:os');
module.exports = async function (req, res, action) {
  const c = await import('../contract.mjs');
  let result;
  if (action === 'upload') {
    if (c.mediaType(req.headers['content-type']) !== 'multipart/form-data') result = new Response(null, { status: 415 });
    else {
      const files = await new Promise((resolve) => req.file('file').upload({ dirname: os.tmpdir() }, (err, files) => resolve(err ? null : files)));
      try {
        const selected = (files ?? []).filter((f) => f.filename !== '');
        result = selected.length === 1 && !Object.hasOwn(req.body ?? {}, 'file')
          ? c.hashBytes(await readFile(selected[0].fd)) : new Response(null, { status: 400 });
      } catch { result = new Response(null, { status: 400 }); }
      finally { await Promise.allSettled((files ?? []).map((f) => rm(f.fd, { force: true }))); }
    }
  } else {
    const body = action === 'deserialize' && req.body !== undefined ? JSON.stringify(req.body) : undefined;
    result = await c[action](action === 'user' ? req.params.id : c.requestFromNode(req, body));
  }
  res.status(result.status);
  for (const [key, value] of result.headers) res.set(key, value);
  return res.end(await result.text());
};
