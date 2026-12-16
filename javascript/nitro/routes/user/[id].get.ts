export default defineEventHandler((event) => {
  const id = getRouterParam(event, 'id', { decode: true });
  if (!id || id.length !== 8 || !/^[0-9]{8}$/.test(id)) {
    throw createError({ statusCode: 400 });
  }
  return { id };
});
