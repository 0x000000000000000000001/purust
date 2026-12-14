// Node.js fallback stubs for Purust.Cache.Bin (native binary cache runs on Go host).
import crypto from "node:crypto";
import fs from "node:fs";

const badBytes = { ok: false, data: null };
const badReader = { ok: false };

export const newWriter = () => ({});
export const newTypeHashCache = () => ({});
export const newHashWriter = () => () => ({});
export const writeU8 = () => () => () => {};
export const writeVarInt = () => () => () => {};
export const writeF64 = () => () => () => {};
export const writeStr = () => () => () => {};
export const writeTypeRef = () => () => () => {};
export const finishWriter = () => () => badBytes;
export const lookupTypePtr = () => () => () => -1;
export const beginTypeNode = (w) => () => w;
export const commitTypeNode = () => () => () => 0;

export const newReader = () => () => badReader;
export const readerTypeCount = () => () => 0;
export const readerTypeStream = () => () => badReader;
export const checkTypeStreamEnd = () => () => {};
export const readU8 = () => () => 0;
export const readVarInt = () => () => 0;
export const readF64 = () => () => 0;
export const readStr = () => () => "";
export const readerOk = () => () => false;
export const readerAtEnd = () => () => false;
export const failReader = () => () => {};
export const binBytesOk = (b) => Boolean(b && b.ok);

export const saveCacheFile = () => () => () => () => () => () => () => false;
export const loadCacheMeta = () => () => () => () => badBytes;
export const loadCacheCode = () => () => () => () => badBytes;
export const loadCacheImpl = () => () => () => () => badBytes;
export const removeCacheFile = () => () => () => {};
export const readBinFile = () => () => badBytes;
export const writeBinFileAtomic = () => () => () => false;
export const fileMatchesSha256 = () => () => () => false;
export const sha256Utf8 = (s) => crypto.createHash("sha256").update(s, "utf8").digest("hex");
export const sha256BinBytes = () => "";
export const exeFingerprint = () => {
  const entry = process.argv[1];
  if (!entry) return "js";
  try {
    const st = fs.statSync(entry, { bigint: true });
    return st.isFile() ? `js:${st.size}:${st.mtimeNs}` : "js";
  } catch {
    return "js";
  }
};
export const fileStamp = (p) => () => {
  try {
    const st = fs.statSync(p, { bigint: true });
    return st.isFile() ? `${st.size}:${st.mtimeNs}` : "";
  } catch {
    return "";
  }
};

export const newLiveState = () => ({ impls: new Map(), ifaces: new Map(), hits: new Set() });
export const freezeLiveState = () => () => {};
export const setOwnerImplHashes = (st) => (owner) => (ks) => (hs) => () => {
  const m = new Map();
  for (let i = 0; i < ks.length && i < hs.length; i++) m.set(ks[i], hs[i]);
  st.impls.set(owner, m);
};
export const lookupImplHash = (st) => (owner) => (ident) => () => st.impls.get(owner)?.get(ident) ?? "";
export const setOwnerIfaceHash = (st) => (owner) => (h) => () => { st.ifaces.set(owner, h); };
export const lookupIfaceHash = (st) => (owner) => () => st.ifaces.get(owner) ?? "";
export const recordHit = (st) => (m) => () => { st.hits.add(m); };
export const wasHit = (st) => (m) => () => st.hits.has(m);

export const newImplMemo = () => new Map();
export const getOrLoadImpl = (m) => (k) => (loader) => () => {
  if (m.has(k)) return m.get(k);
  const v = loader()();
  m.set(k, v);
  return v;
};
