export const newTypeVisitSet = _capHint => ({
  normal: new Set(),
  foreign: new Set(),
});

export const markVisitedType = s => inForeign => ty => {
  if (ty === null || typeof ty !== "object") return false;
  const set = inForeign ? s.foreign : s.normal;
  if (set.has(ty)) return true;
  set.add(ty);
  return false;
};
