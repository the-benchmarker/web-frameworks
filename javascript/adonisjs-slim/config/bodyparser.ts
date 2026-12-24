import { defineConfig } from '@adonisjs/core/bodyparser';

export default defineConfig({
  json: { types: [], convertEmptyStringsToNull: false },
  raw: { types: [] },
  form: { types: [] },
  multipart: { autoProcess: ['/upload'], convertEmptyStringsToNull: false, limit: '20mb' },
});
