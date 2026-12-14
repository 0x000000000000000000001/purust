export const closureImpl = fallback => edges => {
  const n = edges.length;
  if (n > 8192) return fallback(edges);
  const words = (n + 31) >>> 5;
  const rows = new Array(n);
  for (let i = 0; i < n; i++) {
    const bits = new Uint32Array(words);
    const row = edges[i];
    for (let j = 0; j < row.length; j++) {
      const target = row[j];
      if (target < 0 || target >= n) return fallback(edges);
      bits[target >>> 5] |= 1 << (target & 31);
    }
    rows[i] = bits;
  }
  for (let k = 0; k < n; k++) {
    const kw = k >>> 5;
    const km = 1 << (k & 31);
    const through = rows[k];
    for (let i = 0; i < n; i++) {
      if (i === k) continue;
      const r = rows[i];
      if ((r[kw] & km) !== 0) {
        for (let w = 0; w < words; w++) r[w] |= through[w];
      }
    }
  }
  const out = new Array(n);
  for (let i = 0; i < n; i++) {
    const r = rows[i];
    const reach = [];
    for (let w = 0; w < words; w++) {
      let word = r[w];
      const base = w << 5;
      while (word !== 0) {
        const lsb = word & -word;
        const bit = 31 - Math.clz32(lsb);
        reach.push(base + bit);
        word ^= lsb;
      }
    }
    out[i] = reach;
  }
  return out;
};
