const KEYWORDS = new Set([
  "type", "fn", "break", "mod", "as", "gen", "use", "pub",
  "ref", "mut", "move", "let", "if", "loop",
]);
const PLAIN_ASCII_IDENT = /^[A-Za-z0-9_]*$/;

export const sanitizeIdentFastImpl = (_fallback) => (value) => {
  if (PLAIN_ASCII_IDENT.test(value)) {
    return KEYWORDS.has(value) ? value + "_kw" : value;
  }
  let out = "";
  const n = value.length;
  for (let i = 0; i < n; i += 1) {
    const c = value.charCodeAt(i);
    if (
      (c >= 97 && c <= 122) ||
      (c >= 65 && c <= 90) ||
      (c >= 48 && c <= 57) ||
      c === 95
    ) {
      out += value[i];
    } else if (c === 39) {
      out += "_prime";
    } else if (c === 36) {
      out += "_dollar_";
    } else if (c === 45) {
      out += "_minus_";
    } else if (c === 46) {
      out += "_dot_";
    } else if (c === 34) {
      out += "_quote_";
    } else {
      out += "_u" + c + "_";
    }
  }
  return KEYWORDS.has(out) ? out + "_kw" : out;
};
