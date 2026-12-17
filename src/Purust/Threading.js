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

function ownershipWithPrefix(code, arcHelperPrefix) {
  return code.replaceAll("use std::rc::Rc;", "use std::sync::Arc as Rc;")
    .replaceAll("std::rc::Rc::try_unwrap(", arcHelperPrefix + "arc_try_unwrap_fast(")
    .replaceAll("std::rc::Rc::get_mut(", arcHelperPrefix + "arc_get_mut_fast(")
    .replaceAll("std::rc::Rc::unwrap_or_clone(", arcHelperPrefix + "arc_unwrap_or_clone_fast(")
    .replaceAll("std::rc::Rc", "std::sync::Arc")
    .replace(/(?<!\b(?:Send|Sync)) \+ 'static/g, " + Send + Sync + 'static");
}

export const threadedRust = source => mapCode(source, code => ownershipWithPrefix(code, "purust_core::"));

function isSimpleIdent(s) {
  return /^[A-Za-z0-9_]+$/.test(s);
}

function isPerceusTarget(modKey, perceusSet, raw) {
  let t = raw.trim();
  if (t.startsWith("super::")) t = t.slice(7);
  if (t.startsWith("Purs_")) {
    const sep = t.indexOf("::");
    if (sep < 0) return false;
    const m = t.slice(5, sep);
    const ty = t.slice(sep + 2).trim();
    return isSimpleIdent(m) && isSimpleIdent(ty) && perceusSet.has(m + "::" + ty);
  }
  if (t.startsWith("crate::")) {
    const ty = t.slice(7).trim();
    return isSimpleIdent(ty) && perceusSet.has(modKey + "::" + ty);
  }
  if (t.startsWith("self::")) {
    const ty = t.slice(6).trim();
    return isSimpleIdent(ty) && perceusSet.has(modKey + "::" + ty);
  }
  return isSimpleIdent(t) && perceusSet.has(modKey + "::" + t);
}

const KEEP_RC_NEW_PREFIXES = [
  "::Shared(",
  "Value::Class(",
  "Value::ClassShared(",
  "Value::Array(",
  "Value::IntArray(",
  "Value::Int32Array(",
  "Value::NumberArray(",
  "Value::NativeRecord(",
  "Value::NativeArray(",
  "PurustSTBuf::Boxed(",
];

const KEEP_RC_NEW_ARGS = [
  "std::vec::Vec",
  "vec!",
  "Vec::",
];

function rewriteAdtNewCalls(code) {
  const needle = "std::rc::Rc::new(";
  if (!code.includes(needle)) return code;
  let out = "", pos = 0;
  while (true) {
    const idx = code.indexOf(needle, pos);
    if (idx < 0) { out += code.slice(pos); break; }
    out += code.slice(pos, idx);
    const before = code.slice(Math.max(0, idx - 24), idx);
    const after = code.slice(idx + needle.length, idx + needle.length + 16);
    const keep = KEEP_RC_NEW_PREFIXES.some(p => before.endsWith(p))
      || KEEP_RC_NEW_ARGS.some(a => after.startsWith(a));
    out += keep ? needle : "purust_core::adt_new(";
    pos = idx + needle.length;
  }
  return out;
}

function transformGeneratedForPerceus(modKey, perceusSet, rewriteNew, code) {
  let s = code;
  if (s.includes("purust_core::purust_impl_adt!(")) {
    s = s.replace(/purust_core::purust_impl_adt!\(([A-Za-z0-9_]+)\);/g, (m, ty) =>
      perceusSet.has(modKey + "::" + ty) ? `purust_core::purust_impl_perceus_adt!(${ty});` : m
    );
  }
  if (s.includes("std::rc::Rc<")) {
    s = s.replace(/std::rc::Rc<([^<>\n]+)>/g, (m, inner) =>
      isPerceusTarget(modKey, perceusSet, inner) ? `perceus_ptr::PerceusPtr<${inner}>` : m
    );
  }
  if (s.includes("unwrap_class_shared::<") || s.includes("into_class_shared::<")) {
    s = s.replace(/\.(unwrap_class_shared|into_class_shared)::<([^<>\n]+)>/g, (m, fn, inner) => {
      if (!isPerceusTarget(modKey, perceusSet, inner)) return m;
      const rep = fn === "unwrap_class_shared" ? "unwrap_class_perceus" : "into_class_perceus";
      return `.${rep}::<${inner}>`;
    });
  }
  if (rewriteNew) {
    s = rewriteAdtNewCalls(s);
  }
  if (s.includes("std::thread_local!")) {
    s = s.replace(
      /std::thread_local! \{ static ([A-Za-z0-9_]+): perceus_ptr::PerceusPtr<([^<>\n]+)> = purust_core::adt_new\(([^;\n]+)\); \}\s*\1\.with\(std::rc::Rc::clone\)/g,
      "static $1: std::sync::OnceLock<perceus_ptr::PerceusPtr<$2>> = std::sync::OnceLock::new(); $1.get_or_init(|| perceus_ptr::PerceusPtr::new_immortal($3)).clone()"
    );
    s = s.replace(
      /std::thread_local! \{ static __PURUST_BOXED: \[purust_core::Value; (\d+)\] = \[ ([^\]]+) \]; \} __PURUST_BOXED\.with\(\|arr\| arr\[self as usize\]\.clone\(\)\)/g,
      (_m, cnt, items) => {
        const imm = items.replaceAll("purust_core::adt_new(", "purust_core::adt_immortal(");
        return `static __PURUST_BOXED: std::sync::OnceLock<[purust_core::Value; ${cnt}]> = std::sync::OnceLock::new(); __PURUST_BOXED.get_or_init(|| [ ${imm} ])[self as usize].clone()`;
      }
    );
  }
  if (s.includes("module_values::Cell<perceus_ptr::PerceusPtr<")) {
    s = s.replace(
      /(static __PURUST_MODULE_VALUE: purust_core::module_values::Cell<perceus_ptr::PerceusPtr<[^<>\n]+>> = purust_core::module_values::Cell::new\(\);\nlet slot = &__PURUST_MODULE_VALUE;\nslot\.)get_or_init\(/g,
      "$1get_or_init_immortal("
    );
  }
  if (s.includes("std::rc::Rc::")) {
    s = s.replaceAll(".with(std::rc::Rc::clone)", ".with(purust_core::adt_clone)")
      .replaceAll("std::rc::Rc::clone(", "purust_core::adt_clone(")
      .replaceAll("std::rc::Rc::make_mut(", "purust_core::adt_make_mut(")
      .replaceAll("std::rc::Rc::strong_count(", "purust_core::adt_strong_count(")
      .replaceAll("std::rc::Rc::ptr_eq(", "purust_core::adt_ptr_eq(");
  }
  return ownershipWithPrefix(s, "purust_core::");
}

function findLineMarker(source, line) {
  if (source.startsWith(line + "\n")) return 0;
  const idx = source.indexOf("\n" + line + "\n");
  return idx >= 0 ? idx + 1 : -1;
}

function splitUserFfi(source) {
  const idiomaticStart = findLineMarker(source, "mod __purust_ffi {");
  if (idiomaticStart >= 0) {
    const endMarker = "\n} // __purust_ffi_end";
    const endIdx = source.indexOf(endMarker, idiomaticStart);
    if (endIdx >= 0) {
      const splitEnd = endIdx + endMarker.length;
      return [source.slice(0, idiomaticStart), source.slice(idiomaticStart, splitEnd), source.slice(splitEnd)];
    }
  }
  const legacyStart = findLineMarker(source, "// __PURUST_FFI_BEGIN__");
  if (legacyStart >= 0) {
    const endMarker = "\n// __PURUST_FFI_END__";
    const endIdx = source.indexOf(endMarker, legacyStart);
    if (endIdx >= 0) {
      const splitEnd = endIdx + endMarker.length;
      return [source.slice(0, legacyStart), source.slice(legacyStart, splitEnd), source.slice(splitEnd)];
    }
  }
  return [source, "", ""];
}

export const threadedModuleRust = modKey => perceusTypes => upgradeFfiRc => source => {
  if (!perceusTypes.length) return threadedRust(source);
  const perceusSet = new Set(perceusTypes);
  const [preFfi, userFfi, postFfi] = splitUserFfi(source);
  const preOut = mapCode(preFfi, code => transformGeneratedForPerceus(modKey, perceusSet, true, code));
  const ffiOut = userFfi
    ? mapCode(userFfi, code => {
        if (!upgradeFfiRc) return ownershipWithPrefix(code, "purust_core::");
        const c = code.replaceAll("use std::rc::Rc;", "use ::perceus_ptr::PerceusPtr as Rc;");
        return transformGeneratedForPerceus(modKey, perceusSet, false, c);
      })
    : "";
  const postOut = postFfi
    ? mapCode(postFfi, code => transformGeneratedForPerceus(modKey, perceusSet, false, code))
    : "";
  return preOut + ffiOut + postOut;
};

export const threadedPrelude = source => mapCode(source, code => ownershipWithPrefix(code, "crate::")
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
