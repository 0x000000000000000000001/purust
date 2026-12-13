export const isNative = false;

export const defaultJobs = () => 1;

export const newJobPool = () => () => ({ queue: [] });

export const forkRaw = (_pool) => (action) => () => {
  action();
};

export const completeJobImpl = (pool) => (val) => () => {
  pool.queue.push({ ok: true, val });
};

export const failJob = (pool) => (msg) => () => {
  pool.queue.push({ ok: false, msg });
};

export const awaitJobImpl = (pool) => () => {
  const item = pool.queue.shift();
  if (!item) throw new Error('JobPool queue is empty');
  if (!item.ok) throw new Error(item.msg);
  return item.val;
};

export const spawnFutureImpl = (_pool) => (thunk) => () => ({ value: thunk(undefined)() });

export const awaitFutureImpl = (fut) => () => fut.value;

export const parMapEffectImpl = (_jobs) => (fn) => (xs) => () => xs.map((x) => fn(x)());
