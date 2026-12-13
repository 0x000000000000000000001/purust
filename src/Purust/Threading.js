// Apply ownership changes to Rust code, never to literal or comment contents.
// Lifetimes are code; character literals, raw strings and nested comments are not.
function mapCode(source, transform) {
  let result = "", start = 0, i = 0;
  const protect = end => {
    result += transform(source.slice(start, i)) + source.slice(i, end);
    i = start = end;
  };
  while (i < source.length) {
    if (source.startsWith("//", i)) {
      const end = source.indexOf("\n", i + 2);
      protect(end < 0 ? source.length : end);
    } else if (source.startsWith("/*", i)) {
      let end = i + 2, depth = 1;
      while (end < source.length && depth) {
        if (source.startsWith("/*", end)) { depth++; end += 2; }
        else if (source.startsWith("*/", end)) { depth--; end += 2; }
        else end++;
      }
      protect(end);
    } else {
      const raw = /^(?:br|cr|r)(#*)"/.exec(source.slice(i));
      if (raw && (i === 0 || !/[\w]/.test(source[i - 1]))) {
        const close = '"' + raw[1];
        const end = source.indexOf(close, i + raw[0].length);
        protect(end < 0 ? source.length : end + close.length);
      } else if (source[i] === '"') {
        let end = i + 1;
        while (end < source.length) {
          if (source[end] === "\\") end += 2;
          else if (source[end++] === '"') break;
        }
        protect(end);
      } else if (source[i] === "'") {
        const char = /^'(?:\\(?:u\{[0-9a-fA-F_]+\}|x[0-9a-fA-F]{2}|[^\r\n])|[^'\\\r\n])'/u.exec(source.slice(i));
        if (char) protect(i + char[0].length);
        else i++;
      } else i++;
    }
  }
  return result + transform(source.slice(start));
}

function ownership(code) {
  return code.replaceAll("use std::rc::Rc;", "use std::sync::Arc as Rc;")
    .replaceAll("std::rc::Rc", "std::sync::Arc")
    .replace(/(?<!\b(?:Send|Sync)) \+ 'static/g, " + Send + Sync + 'static");
}

export const threadedRust = source => mapCode(source, ownership);
export const threadedPrelude = source => mapCode(source, code => ownership(code)
  .replaceAll(") -> R>),", ") -> R + Send + Sync>),")
  .replaceAll("dyn std::any::Any>", "dyn std::any::Any + Send + Sync>"));

export const rustModules = source => {
  const modules = new Set();
  mapCode(source, code => {
    for (const match of code.matchAll(/\bPurs_([A-Za-z_][A-Za-z0-9_]*)::/g)) modules.add(match[1]);
    return '';
  });
  return [...modules];
};

export const directRustDeps = allowed => source => {
  if (!allowed.length || !source) return [];
  const allowedSet = new Set(allowed);
  const found = new Set();
  const body = source.replace(/^use Purs_[A-Za-z0-9_]+::\*;\r?\n?/gm, '');
  for (const m of body.matchAll(/\bPurs_([A-Za-z_][A-Za-z0-9_]*)::/g)) {
    if (allowedSet.has(m[1])) found.add(m[1]);
  }
  for (const m of body.matchAll(/\b([A-Z][A-Za-z0-9_]*)\b/g)) {
    const tok = m[1];
    if (tok.startsWith('Purs_')) continue;
    let idx = tok.lastIndexOf('_');
    while (idx > 0) {
      const pref = tok.slice(0, idx);
      if (allowedSet.has(pref)) {
        found.add(pref);
        break;
      }
      idx = tok.lastIndexOf('_', idx - 1);
    }
  }
  return [...found].sort();
};

export const scanPurustCoreUsageRaw = sources => {
  const structs = new Set(), gets = new Set(), borrows = new Set(), sets = new Set(), mats = new Set();
  for (const src of sources) {
    for (const m of src.matchAll(/\b(Record_[A-Za-z0-9_]+|TypedRecord_[A-Za-z0-9_]+|ClosedRecord_a)\b/g)) structs.add(m[1]);
    for (const m of src.matchAll(/\.get_([A-Za-z0-9_]+)\(/g)) gets.add(m[1]);
    for (const m of src.matchAll(/\.__purust_borrow_([A-Za-z0-9_]+?)(?:_slow)?\(/g)) borrows.add(m[1]);
    for (const m of src.matchAll(/\.set_([A-Za-z0-9_]+)\(/g)) sets.add(m[1]);
    for (const m of src.matchAll(/\.__purust_materialize_([A-Za-z0-9_]+)\(/g)) mats.add(m[1]);
  }
  const out = [];
  for (const k of structs) out.push('S:' + k);
  for (const k of gets) out.push('G:' + k);
  for (const k of borrows) out.push('B:' + k);
  for (const k of sets) out.push('W:' + k);
  for (const k of mats) out.push('M:' + k);
  return out;
};
