export default defineEventHandler((event) => {
  const query = getRequestURL(event).searchParams;
  const seed = query.get('seed');
  if (query.size !== 1 || seed === null || seed.length !== 8 || !/^[a-z]{8}$/.test(seed)) {
    throw createError({ statusCode: 400 });
  }
  return Array.from({ length: 100 }, () => ({ seed }));
});
