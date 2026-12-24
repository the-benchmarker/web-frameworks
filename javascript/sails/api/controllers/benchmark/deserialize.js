module.exports = { fn: async function () {
  return require('../../benchmark.cjs')(this.req, this.res, 'deserialize');
} };
