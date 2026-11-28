export const inputSize = (fallback) => () => {
  const n = parseInt(process.argv[2], 10);
  return Number.isNaN(n) ? fallback : n;
};
