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
  return code.replaceAll("use std::rc::{Rc, Weak};", "use std::sync::{Arc as Rc, Weak};")
    .replaceAll("use std::rc::{Weak, Rc};", "use std::sync::{Weak, Arc as Rc};")
    .replaceAll("use std::rc::Rc;", "use std::sync::Arc as Rc;")
    .replaceAll("use std::rc::Weak;", "use std::sync::Weak;")
    .replaceAll("std::rc::Rc::try_unwrap(", arcHelperPrefix + "arc_try_unwrap_fast(")
    .replaceAll("std::rc::Rc::get_mut(", arcHelperPrefix + "arc_get_mut_fast(")
    .replaceAll("std::rc::Rc::unwrap_or_clone(", arcHelperPrefix + "arc_unwrap_or_clone_fast(")
    .replaceAll("std::rc::Rc", "std::sync::Arc")
    .replaceAll("std::rc::Weak", "std::sync::Weak")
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
  "PurustShared::from_rc(",
  "Value::Array(",
  "Value::IntArray(",
  "Value::Int32Array(",
  "Value::NumberArray(",
  "Value::Float32Array(",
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

function extractExplicitRcNewTarget(after) {
  const s = after.trimStart();
  let prefix = "";
  let rest = s;
  for (const p of ["super::", "crate::", "self::"]) {
    if (rest.startsWith(p)) { prefix = p; rest = rest.slice(p.length); break; }
  }
  const hasCtorFollow = tail => tail.startsWith("::") || tail.trimStart().startsWith("{");
  if (rest.startsWith("Purs_")) {
    const sep = rest.indexOf("::");
    if (sep < 0) return null;
    const mod = rest.slice(5, sep);
    const afterMod = rest.slice(sep + 2);
    const m = /^([A-Za-z0-9_]+)/.exec(afterMod);
    if (!m || !isSimpleIdent(mod)) return null;
    const ty = m[1];
    if (!hasCtorFollow(afterMod.slice(ty.length))) return null;
    return `${prefix}Purs_${mod}::${ty}`;
  }
  const m = /^([A-Za-z0-9_]+)/.exec(rest);
  if (!m) return null;
  const ty = m[1];
  if (!hasCtorFollow(rest.slice(ty.length))) return null;
  return prefix + ty;
}

function rewritePerceusAdtNewCalls(modKey, perceusSet, code) {
  const needle = "std::rc::Rc::new(";
  if (!code.includes(needle)) return code;
  let out = "", pos = 0;
  while (true) {
    const idx = code.indexOf(needle, pos);
    if (idx < 0) { out += code.slice(pos); break; }
    out += code.slice(pos, idx);
    const before = code.slice(Math.max(0, idx - 24), idx);
    const after = code.slice(idx + needle.length);
    const keepPrefix = KEEP_RC_NEW_PREFIXES.some(p => before.endsWith(p));
    const target = keepPrefix ? null : extractExplicitRcNewTarget(after);
    const usePerceus = target !== null && isPerceusTarget(modKey, perceusSet, target);
    out += usePerceus ? "purust_core::adt_new(" : needle;
    pos = idx + needle.length;
  }
  return out;
}

function rewriteConstOnceCells(code) {
  const head = "std::thread_local! { static __PURUST_CONST_";
  if (!code.includes(head)) return code;
  let out = "", pos = 0;
  while (true) {
    const idx = code.indexOf(head, pos);
    if (idx < 0) { out += code.slice(pos); break; }
    out += code.slice(pos, idx);
    const kindStart = idx + head.length;
    let kind = null;
    if (code.startsWith("CTOR: std::cell::OnceCell<", kindStart)) kind = "CTOR";
    else if (code.startsWith("REC: std::cell::OnceCell<", kindStart)) kind = "REC";
    if (!kind) { out += head; pos = kindStart; continue; }
    const cellName = "__PURUST_CONST_" + kind;
    const tyStart = kindStart + kind.length + ": std::cell::OnceCell<".length;
    const mid = "> = const { std::cell::OnceCell::new() }; } " + cellName + ".with(|__slot| __slot.get_or_init(|| { ";
    const midIdx = code.indexOf(mid, tyStart);
    if (midIdx < 0) { out += head; pos = kindStart; continue; }
    const ty = code.slice(tyStart, midIdx);
    if (ty.includes("\n")) { out += head; pos = kindStart; continue; }
    const exprStart = midIdx + mid.length;
    let depth = 1, i = exprStart;
    while (i < code.length && depth > 0) {
      const ch = code[i];
      if (ch === '"') {
        i++;
        while (i < code.length) {
          if (code[i] === "\\") i += 2;
          else if (code[i++] === '"') break;
        }
        continue;
      }
      if (ch === "'") {
        const cm = /^'(?:\\(?:u\{[0-9a-fA-F_]+\}|x[0-9a-fA-F]{2}|[^\r\n])|[^'\\\r\n])'/u.exec(code.slice(i));
        if (cm) { i += cm[0].length; continue; }
      }
      if (ch === "{") depth++;
      else if (ch === "}") depth--;
      if (depth > 0) i++;
    }
    const tail = "}).clone())";
    if (depth !== 0 || !code.startsWith(tail, i)) { out += head; pos = kindStart; continue; }
    const expr = rewriteConstOnceCells(code.slice(exprStart, i));
    out += `static ${cellName}: std::sync::OnceLock<${ty}> = std::sync::OnceLock::new(); ${cellName}.get_or_init(|| purust_core::module_values::with_immortal_heap(|| { let __v = { ${expr} }; purust_core::PurustFreeze::freeze_immortal(&__v); __v })).clone()`;
    pos = i + tail.length;
  }
  return out;
}

function isFreezableCellType(ty) {
  return (ty.startsWith("perceus_ptr::PerceusPtr<") && ty.endsWith(">") && !ty.slice(24, -1).includes("<"))
    || ty === "purust_core::Value"
    || ty === "purust_core::PursString"
    || ty === "purust_core::PurustRecord"
    || (ty.startsWith("purust_core::Record_") && isSimpleIdent(ty.slice(13)));
}

function transformGeneratedForPerceus(modKey, perceusSet, rewriteNew, code) {
  let s = code;
  if (s.includes("purust_core::purust_impl_adt!(")) {
    s = s.replace(/purust_core::purust_impl_adt!\(([A-Za-z0-9_]+)\);/g, (m, ty) =>
      perceusSet.has(modKey + "::" + ty) ? `purust_core::purust_impl_perceus_adt!(${ty});` : m
    );
  }
  if (s.includes("purust_core::purust_impl_arena_adt!(")) {
    s = s.replace(/purust_core::purust_impl_arena_adt!\(([A-Za-z0-9_]+)\);/g, (m, ty) =>
      perceusSet.has(modKey + "::" + ty) ? `purust_core::purust_impl_perceus_arena_adt!(${ty});` : m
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
  } else {
    s = rewritePerceusAdtNewCalls(modKey, perceusSet, s);
  }
  if (s.includes("std::thread_local!")) {
    s = s.replace(
      /std::thread_local! \{ static ([A-Za-z0-9_]+): perceus_ptr::PerceusPtr<([^<>\n]+)> = purust_core::adt_new\(([^;\n]+)\); \}\s*\1\.with\(std::rc::Rc::clone\)/g,
      "static $1: std::sync::OnceLock<perceus_ptr::PerceusPtr<$2>> = std::sync::OnceLock::new(); $1.get_or_init(|| purust_core::module_values::with_immortal_heap(|| perceus_ptr::PerceusPtr::new_immortal($3))).clone()"
    );
    s = s.replace(
      /std::thread_local! \{ static __PURUST_BOXED: \[purust_core::Value; (\d+)\] = \[ ([^\]]+) \]; \} __PURUST_BOXED\.with\(\|arr\| arr\[self as usize\]\.clone\(\)\)/g,
      (_m, cnt, items) => {
        const imm = items.replaceAll("purust_core::adt_new(", "purust_core::adt_immortal(");
        return `static __PURUST_BOXED: std::sync::OnceLock<[purust_core::Value; ${cnt}]> = std::sync::OnceLock::new(); __PURUST_BOXED.get_or_init(|| purust_core::module_values::with_immortal_heap(|| [ ${imm} ]))[self as usize].clone()`;
      }
    );
  }
  if (s.includes("static __PURUST_MODULE_VALUE: purust_core::module_values::Cell<")) {
    s = s.replace(
      /(static __PURUST_MODULE_VALUE: purust_core::module_values::Cell<([^>\n]+(?:<[^<>\n]+>)?)> = purust_core::module_values::Cell::new\(\);\nlet slot = &__PURUST_MODULE_VALUE;\n(?:let [A-Za-z0-9_]+: &[^\n=]+ = )?slot\.)get_or_init\(/g,
      (m, prefix, ty) => isFreezableCellType(ty) ? `${prefix}get_or_init_immortal(` : m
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
  const preOut = rewriteConstOnceCells(mapCode(preFfi, code => transformGeneratedForPerceus(modKey, perceusSet, true, code)));
  const ffiOut = userFfi
    ? mapCode(userFfi, code => {
        if (!upgradeFfiRc) return ownershipWithPrefix(code, "purust_core::");
        const c = code.replaceAll("use std::rc::Rc;", "use ::perceus_ptr::PerceusPtr as Rc;");
        return transformGeneratedForPerceus(modKey, perceusSet, false, c);
      })
    : "";
  const postOut = postFfi
    ? rewriteConstOnceCells(mapCode(postFfi, code => transformGeneratedForPerceus(modKey, perceusSet, false, code)))
    : "";
  return preOut + ffiOut + postOut;
};

const THREADED_FUNC_ADAPTERS_STORAGE = `    const SHARDS: usize = 64;
    #[repr(align(64))]
    struct AdapterShard {
        count: std::sync::atomic::AtomicUsize,
        map: std::sync::RwLock<HashMap<usize, std::boxed::Box<dyn std::any::Any + Send + Sync>>>,
    }
    static GLOBAL_COUNT: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
    static TABLE: std::sync::OnceLock<std::boxed::Box<[AdapterShard; SHARDS]>> = std::sync::OnceLock::new();
    #[inline(always)]
    fn shard_idx(ptr: usize) -> usize {
        ((ptr >> 5).wrapping_mul(0x9e37_79b9_7f4a_7c15usize)) & (SHARDS - 1)
    }
    #[inline]
    fn table() -> &'static [AdapterShard; SHARDS] {
        TABLE.get_or_init(|| {
            std::boxed::Box::new(std::array::from_fn(|_| AdapterShard {
                count: std::sync::atomic::AtomicUsize::new(0),
                map: std::sync::RwLock::new(HashMap::new()),
            }))
        })
    }
    #[inline]
    pub fn insert(ptr: usize, orig: std::boxed::Box<dyn std::any::Any + Send + Sync>) {
        let shard = &table()[shard_idx(ptr)];
        if let Ok(mut map) = shard.map.write() {
            if map.insert(ptr, orig).is_none() {
                shard.count.fetch_add(1, std::sync::atomic::Ordering::Release);
                GLOBAL_COUNT.fetch_add(1, std::sync::atomic::Ordering::Release);
            }
        }
    }
    #[inline]
    pub fn get_cloned<F: Clone + Send + Sync + 'static>(ptr: usize) -> Option<F> {
        if GLOBAL_COUNT.load(std::sync::atomic::Ordering::Acquire) == 0 {
            return None;
        }
        let shard = &table()[shard_idx(ptr)];
        if shard.count.load(std::sync::atomic::Ordering::Acquire) == 0 {
            return None;
        }
        let map = shard.map.read().ok()?;
        map.get(&ptr).and_then(|b| b.downcast_ref::<F>()).cloned()
    }
    #[inline]
    pub fn remove(ptr: usize) {
        if GLOBAL_COUNT.load(std::sync::atomic::Ordering::Acquire) == 0 {
            return;
        }
        let shard = &table()[shard_idx(ptr)];
        if shard.count.load(std::sync::atomic::Ordering::Acquire) == 0 {
            return;
        }
        if let Ok(mut map) = shard.map.write() {
            if map.remove(&ptr).is_some() {
                GLOBAL_COUNT.fetch_sub(1, std::sync::atomic::Ordering::Release);
                shard.count.fetch_sub(1, std::sync::atomic::Ordering::Release);
            }
        }
    }`;

function rewriteThreadedFuncAdapters(source) {
  const startMarker = "    // __PURUST_FUNC_ADAPTERS_STORAGE_BEGIN__\n";
  const endMarker = "    // __PURUST_FUNC_ADAPTERS_STORAGE_END__";
  const startIdx = source.indexOf(startMarker);
  if (startIdx < 0) return source;
  const endIdx = source.indexOf(endMarker, startIdx + startMarker.length);
  if (endIdx < 0) return source;
  return source.slice(0, startIdx) + THREADED_FUNC_ADAPTERS_STORAGE + "\n" + source.slice(endIdx + endMarker.length);
}

export const threadedPrelude = source => rewriteThreadedFuncAdapters(mapCode(source, code => ownershipWithPrefix(code, "crate::")
  .replaceAll(") -> R>),", ") -> R + Send + Sync>),")
  .replaceAll("dyn std::any::Any>", "dyn std::any::Any + Send + Sync>")
  .replaceAll(
    "std::thread_local! { static EMPTY: UnknownType = Value::Array(std::sync::Arc::new(Vec::new())); }",
    "std::thread_local! { static EMPTY: UnknownType = crate::module_values::with_immortal_heap(|| Value::Array(std::sync::Arc::new(Vec::new()))); }"
  )));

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
  const structs = new Set(), gets = new Set(), borrows = new Set(), sets = new Set(), mats = new Set(), mutated = new Set();
  for (const src of sources) {
    for (const m of src.matchAll(/\b(Record_[A-Za-z0-9_]+|TypedRecord_[A-Za-z0-9_]+|ClosedRecord_a)\b/g)) structs.add(m[1]);
    for (const m of src.matchAll(/\b(Record_[A-Za-z0-9_]+|TypedRecord_[A-Za-z0-9_]+|ClosedRecord_a)::make_mut_in_value\(/g)) mutated.add(m[1]);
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
  for (const k of mutated) out.push('U:' + k);
  return out;
};

// --- Item-level Rust FFI reachability & single-threaded dead-item pruning ---

function stripCodeCommentsAndStrings(src) {
  let out = "";
  let i = 0;
  while (i < src.length) {
    if (src.startsWith("//", i)) {
      const end = src.indexOf("\n", i + 2);
      const stop = end < 0 ? src.length : end;
      out += " ".repeat(stop - i);
      i = stop;
    } else if (src.startsWith("/*", i)) {
      let end = i + 2, depth = 1;
      while (end < src.length && depth > 0) {
        if (src.startsWith("/*", end)) { depth++; end += 2; }
        else if (src.startsWith("*/", end)) { depth--; end += 2; }
        else end++;
      }
      out += " ".repeat(end - i);
      i = end;
    } else {
      const raw = /^(?:br|cr|r)(#*)"/.exec(src.slice(i));
      if (raw && (i === 0 || !/[\w]/.test(src[i - 1]))) {
        const close = '"' + raw[1];
        const end = src.indexOf(close, i + raw[0].length);
        const stop = end < 0 ? src.length : end + close.length;
        out += " ".repeat(stop - i);
        i = stop;
      } else if (src[i] === '"') {
        let end = i + 1;
        while (end < src.length) {
          if (src[end] === "\\") end += 2;
          else if (src[end++] === '"') break;
        }
        out += " ".repeat(end - i);
        i = end;
      } else if (src[i] === "'") {
        const ch = /^'(?:\\(?:u\{[0-9a-fA-F_]+\}|x[0-9a-fA-F]{2}|[^\r\n])|[^'\\\r\n])'/u.exec(src.slice(i));
        if (ch) {
          out += " ".repeat(ch[0].length);
          i += ch[0].length;
        } else {
          out += src[i++];
        }
      } else {
        out += src[i++];
      }
    }
  }
  return out;
}

function splitRustTopItems(src) {
  if (!src || !src.trim()) return [];
  const code = stripCodeCommentsAndStrings(src);
  const items = [];
  let i = 0;
  const n = src.length;

  const skipWs = pos => {
    while (pos < n && /\s/.test(code[pos])) pos++;
    return pos;
  };

  while (true) {
    const start = skipWs(i);
    if (start >= n) break;
    let cur = start;
    // Consume leading outer attributes #[...] or inner attributes #![...]
    let isInnerAttr = false;
    while (cur < n && code[cur] === '#') {
      if (code[cur + 1] === '!') {
        isInnerAttr = true;
      }
      const br = code.indexOf('[', cur);
      if (br < 0) return null;
      let d = 1, k = br + 1;
      while (k < n && d > 0) {
        if (code[k] === '[') d++;
        else if (code[k] === ']') d--;
        k++;
      }
      if (d !== 0) return null;
      cur = skipWs(k);
      if (isInnerAttr) {
        items.push({ text: src.slice(start, k), code: code.slice(start, k), innerAttr: true });
        i = k;
        break;
      }
    }
    if (isInnerAttr) continue;
    const headerStart = cur;
    const endsWithSemiOnly = /^(?:pub(?:\([^)]*\))?\s+)?(?:use|static|const|type)\b/.test(code.slice(headerStart, headerStart + 40));
    let braceDepth = 0, parenDepth = 0, bracketDepth = 0;
    let sawBrace = false;
    let openBracePos = -1;
    while (cur < n) {
      const ch = code[cur];
      if (ch === '(') parenDepth++;
      else if (ch === ')') parenDepth--;
      else if (ch === '[') bracketDepth++;
      else if (ch === ']') bracketDepth--;
      else if (ch === '{') {
        if (braceDepth === 0 && parenDepth === 0 && bracketDepth === 0 && openBracePos < 0) {
          openBracePos = cur;
        }
        braceDepth++;
        sawBrace = true;
      } else if (ch === '}') {
        braceDepth--;
        if (braceDepth < 0) return null;
        if (!endsWithSemiOnly && braceDepth === 0 && parenDepth === 0 && bracketDepth === 0 && sawBrace) {
          cur++;
          break;
        }
      } else if (ch === ';' && braceDepth === 0 && parenDepth === 0 && bracketDepth === 0) {
        cur++;
        break;
      }
      cur++;
    }
    if (braceDepth !== 0 || parenDepth !== 0 || bracketDepth !== 0) return null;
    items.push({
      text: src.slice(start, cur),
      code: code.slice(start, cur),
      headerCode: code.slice(headerStart, openBracePos >= 0 ? openBracePos : cur),
      sigText: openBracePos >= 0 ? src.slice(start, openBracePos) : null,
      innerAttr: false,
    });
    i = cur;
  }
  return items;
}

const THREADED_MARKERS = [
  "pub async fn ",
  "purust_core::aff",
  "CancelToken",
  "tokio::",
  "thread::spawn",
  "thread::Builder",
  "rayon::",
];

function codeHasThreadedMarker(code) {
  return THREADED_MARKERS.some(m => code.includes(m));
}

function codeHasNonSyncStatic(code) {
  return /\bstatic\s+(?:mut\s+)?[A-Za-z_][A-Za-z0-9_]*\s*:\s*(?:(?:std::sync::)?OnceLock\s*<[^;]*\bRc\s*<|(?:std::sync::)?Mutex\s*<[^;]*\b(?:crate::UnknownType|purust_core::Value)\b)/.test(code);
}

function extractUseNames(useCode) {
  const names = [];
  let isWildcard = false;
  const body = useCode.replace(/^\s*(?:pub(?:\([^)]*\))?\s+)?use\s+/, "").replace(/;\s*$/, "").trim();
  const walk = s => {
    const brace = s.indexOf("{");
    if (brace >= 0) {
      const close = s.lastIndexOf("}");
      if (close > brace) {
        let depth = 0, segStart = brace + 1;
        for (let k = brace + 1; k <= close; k++) {
          const ch = s[k];
          if (ch === "{") depth++;
          else if (ch === "}") depth--;
          if ((ch === "," && depth === 0) || k === close) {
            const seg = s.slice(segStart, k).trim();
            if (seg) walk(seg);
            segStart = k + 1;
          }
        }
        return;
      }
    }
    const asM = /\bas\s+([A-Za-z_][A-Za-z0-9_]*)\s*$/.exec(s);
    if (asM) { names.push(asM[1]); return; }
    if (s.endsWith("*")) { isWildcard = true; return; }
    const last = s.split("::").pop().trim();
    if (/^[A-Za-z_][A-Za-z0-9_]*$/.test(last) && last !== "self") names.push(last);
  };
  walk(body);
  return { names, isWildcard };
}

function parseFfiItems(src) {
  const raw = splitRustTopItems(src);
  if (raw === null) return null;
  const parsed = [];
  for (const it of raw) {
    if (it.innerAttr) {
      parsed.push({
        kind: "innerAttr",
        definedNames: [],
        isPub: true,
        isAsync: false,
        fnName: null,
        implIdents: [],
        refs: new Set(),
        pursRefs: [],
        requiresThreaded: false,
        nonSyncStatic: false,
        text: it.text,
        sigText: null,
      });
      continue;
    }
    const hdr = it.headerCode.trim();
    if (/^(?:macro_rules!|include!)\b/.test(hdr)) return null;
    if (/^(?:pub(?:\([^)]*\))?\s+)?mod\s+[A-Za-z_]/.test(hdr)) return null;

    let kind = "other";
    let definedNames = [];
    let isPub = /^pub\b/.test(hdr);
    let isAsync = false;
    let fnName = null;
    let implIdents = [];
    let isWildcardUse = false;

    if (/^(?:pub(?:\([^)]*\))?\s+)?use\b/.test(hdr)) {
      kind = "use";
      const u = extractUseNames(it.code);
      definedNames = u.names;
      isWildcardUse = u.isWildcard;
    } else {
      const fnM = /^(?:pub(?:\([^)]*\))?\s+)?(?:const\s+)?(async\s+)?(?:unsafe\s+)?(?:extern\s+)?fn\s+([A-Za-z_][A-Za-z0-9_]*)/.exec(hdr);
      if (fnM) {
        kind = "fn";
        isAsync = Boolean(fnM[1]);
        fnName = fnM[2];
        definedNames = [fnName];
      } else {
        const stM = /^(?:pub(?:\([^)]*\))?\s+)?(static|const)\s+(?:mut\s+)?([A-Za-z_][A-Za-z0-9_]*)/.exec(hdr);
        if (stM) {
          kind = stM[1];
          definedNames = [stM[2]];
        } else {
          const tyM = /^(?:pub(?:\([^)]*\))?\s+)?(type|struct|enum|trait)\s+([A-Za-z_][A-Za-z0-9_]*)/.exec(hdr);
          if (tyM) {
            kind = tyM[1];
            definedNames = [tyM[2]];
          } else if (/^(?:unsafe\s+)?impl\b/.test(hdr)) {
            kind = "impl";
            for (const m of hdr.matchAll(/\b([A-Z][A-Za-z0-9_]*)\b/g)) implIdents.push(m[1]);
          } else if (/^extern\b/.test(hdr)) {
            kind = "extern";
            for (const m of it.code.matchAll(/\b(?:fn|static)\s+(?:mut\s+)?([A-Za-z_][A-Za-z0-9_]*)/g)) {
              definedNames.push(m[1]);
            }
          } else {
            return null;
          }
        }
      }
    }

    const refs = new Set();
    for (const m of it.code.matchAll(/\b([A-Za-z_][A-Za-z0-9_]*)\b/g)) refs.add(m[1]);
    for (const d of definedNames) refs.delete(d);

    const pursRefs = [];
    for (const m of it.code.matchAll(/\bPurs_([A-Za-z_][A-Za-z0-9_]*)(?:::([A-Za-z_][A-Za-z0-9_]*))?/g)) {
      pursRefs.push({ modKey: m[1], sym: m[2] || "" });
    }

    parsed.push({
      kind,
      definedNames,
      isPub,
      isAsync,
      fnName,
      implIdents,
      isWildcardUse,
      refs,
      pursRefs,
      requiresThreaded: codeHasThreadedMarker(it.code),
      nonSyncStatic: kind === "static" && codeHasNonSyncStatic(it.code),
      text: it.text,
      code: it.code,
      sigText: it.sigText,
    });
  }
  return parsed;
}

const DEAD_PROCESS_EXIT_EMIT = 'purust_emitter_emit(&process_emitter(), "exit", vec![crate::mk_int(code)]);';

function stripDeadProcessExit(modPrefix, item, allowDeadExitElide) {
  if (!allowDeadExitElide || modPrefix !== "Node_Process_") return item;
  if (item.kind !== "fn") return item;
  if (item.fnName !== "Node_Process_exit" && item.fnName !== "Node_Process_exitImpl") return item;
  if (!item.text.includes(DEAD_PROCESS_EXIT_EMIT)) return item;
  const nextText = item.text.replace(DEAD_PROCESS_EXIT_EMIT, "");
  const nextCode = stripCodeCommentsAndStrings(nextText);
  const refs = new Set();
  for (const m of nextCode.matchAll(/\b([A-Za-z_][A-Za-z0-9_]*)\b/g)) refs.add(m[1]);
  for (const d of item.definedNames) refs.delete(d);
  const pursRefs = [];
  for (const m of nextCode.matchAll(/\bPurs_([A-Za-z_][A-Za-z0-9_]*)(?:::([A-Za-z_][A-Za-z0-9_]*))?/g)) {
    pursRefs.push({ modKey: m[1], sym: m[2] || "" });
  }
  return {
    ...item,
    text: nextText,
    code: nextCode,
    refs,
    pursRefs,
    requiresThreaded: codeHasThreadedMarker(nextCode),
  };
}

function computeClosure(items, seedIdxs) {
  const byDef = new Map();
  for (let idx = 0; idx < items.length; idx++) {
    for (const d of items[idx].definedNames) {
      if (!byDef.has(d)) byDef.set(d, []);
      byDef.get(d).push(idx);
    }
  }
  const kept = new Set(seedIdxs);
  const queue = [...seedIdxs];
  const addIdx = idx => {
    if (!kept.has(idx)) {
      kept.add(idx);
      queue.push(idx);
    }
  };
  while (queue.length > 0) {
    const idx = queue.pop();
    const it = items[idx];
    for (const r of it.refs) {
      const defs = byDef.get(r);
      if (defs) {
        for (const dIdx of defs) addIdx(dIdx);
      }
    }
    // Keep any `impl` block targeting a type defined by this item
    if (it.kind === "struct" || it.kind === "enum" || it.kind === "type" || it.kind === "trait") {
      for (let j = 0; j < items.length; j++) {
        if (items[j].kind === "impl" && items[j].implIdents.some(nm => it.definedNames.includes(nm))) {
          addIdx(j);
        }
      }
    }
  }
  return kept;
}

function modKeyToDotted(modKey) {
  return modKey.replaceAll("_", ".");
}

export const analyzeFfiSummary = modPrefix => ffiContent => {
  if (!ffiContent || !ffiContent.trim()) {
    return { canSplit: true, wholeThreaded: false, wholeCrates: [], exports: [] };
  }
  const wholeCode = stripCodeCommentsAndStrings(ffiContent);
  const wholeThreaded = codeHasThreadedMarker(wholeCode) || codeHasNonSyncStatic(wholeCode);
  const wholeCratesSet = new Set();
  for (const m of wholeCode.matchAll(/\bPurs_([A-Za-z_][A-Za-z0-9_]*)::/g)) {
    wholeCratesSet.add(m[1]);
  }
  const wholeCrates = [...wholeCratesSet];

  const baseItems = parseFfiItems(ffiContent);
  if (baseItems === null) {
    return { canSplit: false, wholeThreaded, wholeCrates, exports: [] };
  }

  // Note: for `Node_Process_exit` / `Node_Process_exitImpl`, `process_emitter()`
  // can only ever have listeners if `Node_Process_process` itself is reachable
  // (which already marks `process` as threaded=true).
  const items = baseItems.map(it => stripDeadProcessExit(modPrefix, it, true));
  const exportsList = [];

  for (let idx = 0; idx < items.length; idx++) {
    const it = items[idx];
    if (it.kind !== "fn" || !it.isPub || !it.fnName) continue;
    const closure = computeClosure(items, [idx]);
    let threaded = false;
    const crates = new Set();
    const helperRefs = [];
    for (const j of closure) {
      const cur = items[j];
      if (cur.requiresThreaded || cur.nonSyncStatic) threaded = true;
      for (const pr of cur.pursRefs) {
        crates.add(pr.modKey);
        if (pr.sym) helperRefs.push({ modKey: pr.modKey, sym: pr.sym });
      }
    }
    const shortName = it.fnName.startsWith(modPrefix) ? it.fnName.slice(modPrefix.length) : it.fnName;
    exportsList.push({
      name: shortName,
      fullName: it.fnName,
      threaded,
      crates: [...crates],
      helperRefs,
    });
  }

  return { canSplit: true, wholeThreaded, wholeCrates, exports: exportsList };
};

export const pruneFfiForSingleThreaded = modPrefix => ffiContent => threadedModKeys => {
  if (!ffiContent || !ffiContent.trim()) return { pruned: false, code: ffiContent, omittedExports: [] };
  const baseItems = parseFfiItems(ffiContent);
  if (baseItems === null) return { pruned: false, code: ffiContent, omittedExports: [] };

  const threadedKeySet = new Set(threadedModKeys);
  const itemTouchesThreadedCrate = it => it.pursRefs.some(pr => threadedKeySet.has(pr.modKey));
  const needsPruning = baseItems.some(it =>
    it.requiresThreaded || it.nonSyncStatic || itemTouchesThreadedCrate(it)
  );
  if (!needsPruning) return { pruned: false, code: ffiContent, omittedExports: [] };

  // In single-threaded mode, `Node.Process.process` itself is threaded so it is
  // guaranteed unreachable; the exit-emitter hook inside exit/exitImpl is a no-op.
  const items = baseItems.map(it => stripDeadProcessExit(modPrefix, it, true));

  // Keep every item whose transitive closure is purely single-threaded-safe
  // (making the pruned crate 100% invariant for incremental build caching).
  const seeds = [];
  for (let idx = 0; idx < items.length; idx++) {
    const it = items[idx];
    if (it.kind === "innerAttr") {
      seeds.push(idx);
    } else if (it.kind === "fn" && it.isPub && it.fnName && !it.isAsync) {
      const cl = computeClosure(items, [idx]);
      let ok = true;
      for (const j of cl) {
        const cur = items[j];
        if (cur.requiresThreaded || cur.nonSyncStatic || itemTouchesThreadedCrate(cur)) {
          ok = false;
          break;
        }
      }
      if (ok) seeds.push(idx);
    } else if ((it.kind === "type" || it.kind === "struct" || it.kind === "enum" || it.kind === "trait") && it.isPub) {
      const cl = computeClosure(items, [idx]);
      let ok = true;
      for (const j of cl) {
        const cur = items[j];
        if (cur.requiresThreaded || cur.nonSyncStatic || itemTouchesThreadedCrate(cur)) {
          ok = false;
          break;
        }
      }
      if (ok) seeds.push(idx);
    }
  }

  const kept = computeClosure(items, seeds);
  const stubbedIdxs = new Set();
  const omittedExports = [];
  const sigRefIdents = new Set();
  for (let idx = 0; idx < items.length; idx++) {
    if (kept.has(idx)) continue;
    const it = items[idx];
    if (it.kind === "fn" && it.isPub && it.fnName) {
      const shortName = it.fnName.startsWith(modPrefix) ? it.fnName.slice(modPrefix.length) : it.fnName;
      let canStub = !it.isAsync && Boolean(it.sigText);
      if (canStub) {
        const sigCode = stripCodeCommentsAndStrings(it.sigText);
        for (const m of sigCode.matchAll(/\bPurs_([A-Za-z_][A-Za-z0-9_]*)/g)) {
          if (threadedKeySet.has(m[1])) canStub = false;
        }
        if (canStub) {
          stubbedIdxs.add(idx);
          for (const m of sigCode.matchAll(/\b([A-Za-z_][A-Za-z0-9_]*)\b/g)) sigRefIdents.add(m[1]);
        }
      }
      if (!canStub) {
        omittedExports.push(shortName);
        omittedExports.push(it.fnName);
      }
    }
  }
  for (let idx = 0; idx < items.length; idx++) {
    const it = items[idx];
    if (it.kind === "use" && !itemTouchesThreadedCrate(it)) {
      if (it.isWildcardUse || it.definedNames.some(d => sigRefIdents.has(d))) {
        kept.add(idx);
      }
    }
  }

  const outParts = [];
  for (let idx = 0; idx < items.length; idx++) {
    if (kept.has(idx)) {
      outParts.push(items[idx].text);
    } else if (stubbedIdxs.has(idx)) {
      outParts.push(items[idx].sigText.trimEnd() + " { unimplemented!() }");
    }
  }
  return { pruned: true, code: outParts.join("\n\n") + "\n", omittedExports };
};
