let lastNanos = 0;

export const prepared = (input) => () => input;

export const measure = (thunk) => () => {
  const start = process.hrtime.bigint();
  const result = thunk();
  lastNanos = Number(process.hrtime.bigint() - start);
  return result;
};

export const measureEffect = (effect) => () => {
  const start = process.hrtime.bigint();
  const result = effect();
  lastNanos = Number(process.hrtime.bigint() - start);
  return result;
};

export const report = (name) => (size) => (digest) => () => {
  console.log(`${name}\t${size}\t${lastNanos}\t0\t0\t${digest}`);
};
