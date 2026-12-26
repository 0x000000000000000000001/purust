// Visit only code spans. Literals and comments are left byte-exact, including
// nested comments, raw strings, Unicode characters and Rust lifetimes.
fn purust_rust_word(byte: u8) -> bool {
    byte.is_ascii_alphanumeric() || byte == b'_'
}

// Matches ^'(?:\\(?:u\{[0-9a-fA-F_]+\}|x[0-9a-fA-F]{2}|[^\r\n])|[^'\\\r\n])' in O(1).
fn purust_match_char_literal(source: &str, i: usize) -> Option<usize> {
    let bytes = source.as_bytes();
    if bytes.get(i) != Some(&b'\'') || i + 2 >= bytes.len() {
        return None;
    }
    let next = bytes[i + 1];
    if next == b'\\' {
        let mut p = i + 2;
        if p >= bytes.len() {
            return None;
        }
        match bytes[p] {
            b'u' if bytes.get(p + 1) == Some(&b'{') => {
                p += 2;
                let start = p;
                while p < bytes.len() && (bytes[p].is_ascii_hexdigit() || bytes[p] == b'_') {
                    p += 1;
                }
                if p > start && bytes.get(p) == Some(&b'}') && bytes.get(p + 1) == Some(&b'\'') {
                    return Some(p + 2);
                }
                None
            }
            b'x' => {
                if p + 3 < bytes.len()
                    && bytes[p + 1].is_ascii_hexdigit()
                    && bytes[p + 2].is_ascii_hexdigit()
                    && bytes[p + 3] == b'\''
                {
                    return Some(p + 4);
                }
                None
            }
            b'\r' | b'\n' => None,
            _ => {
                let ch = source[p..].chars().next()?;
                p += ch.len_utf8();
                if bytes.get(p) == Some(&b'\'') { Some(p + 1) } else { None }
            }
        }
    } else if next == b'\'' || next == b'\r' || next == b'\n' {
        None
    } else {
        let ch = source[i + 1..].chars().next()?;
        let p = i + 1 + ch.len_utf8();
        if bytes.get(p) == Some(&b'\'') { Some(p + 1) } else { None }
    }
}

fn purust_visit_rust_code(source: &str, mut visit: impl FnMut(usize, usize)) {
    let bytes = source.as_bytes();
    let (mut start, mut i) = (0, 0);
    while i < bytes.len() {
        let rest = &source[i..];
        let mut protected = None;
        if rest.starts_with("//") {
            protected = Some(rest.find('\n').map(|n| i + n).unwrap_or(bytes.len()));
        } else if rest.starts_with("/*") {
            let (mut end, mut depth) = (i + 2, 1);
            while end < bytes.len() && depth > 0 {
                if source[end..].starts_with("/*") { depth += 1; end += 2; }
                else if source[end..].starts_with("*/") { depth -= 1; end += 2; }
                else { end += source[end..].chars().next().unwrap().len_utf8(); }
            }
            protected = Some(end);
        } else {
            // Raw string recognition is needed only at r/br/cr, at a JS-style
            // ASCII word boundary. No regex is run at every ordinary character.
            let boundary = i == 0 || !purust_rust_word(bytes[i - 1]);
            let prefix = if bytes[i] == b'r' { 1 }
                else if rest.starts_with("br") || rest.starts_with("cr") { 2 }
                else { 0 };
            if boundary && prefix != 0 {
                let mut opening = i + prefix;
                while opening < bytes.len() && bytes[opening] == b'#' { opening += 1; }
                if bytes.get(opening) == Some(&b'"') {
                    let close = format!("\"{}", &source[i + prefix..opening]);
                    protected = Some(source[opening + 1..].find(&close)
                        .map(|n| opening + 1 + n + close.len()).unwrap_or(bytes.len()));
                }
            }
            if protected.is_none() && bytes[i] == b'"' {
                let mut end = i + 1;
                while end < bytes.len() {
                    let ch = source[end..].chars().next().unwrap();
                    end += ch.len_utf8();
                    if ch == '\\' && end < bytes.len() { end += source[end..].chars().next().unwrap().len_utf8(); }
                    else if ch == '"' { break; }
                }
                protected = Some(end);
            } else if protected.is_none() && bytes[i] == b'\'' {
                protected = purust_match_char_literal(source, i);
            }
        }
        if let Some(end) = protected {
            visit(start, i);
            start = end;
            i = end;
        } else {
            i += if bytes[i].is_ascii() { 1 } else { rest.chars().next().unwrap().len_utf8() };
        }
    }
    visit(start, source.len());
}

fn purust_map_rust_code(source: &str, mut transform: impl FnMut(&str, &mut String)) -> String {
    let mut result = String::with_capacity(source.len());
    let mut copied = 0;
    purust_visit_rust_code(source, |start, end| {
        result.push_str(&source[copied..start]);
        transform(&source[start..end], &mut result);
        copied = end;
    });
    result.push_str(&source[copied..]);
    result
}

fn purust_thread_ownership(code: &str, arc_helper_prefix: &str, result: &mut String) {
    let replaced;
    let code = if code.contains("std::rc::") {
        replaced = code
            .replace("use std::rc::{Rc, Weak};", "use std::sync::{Arc as Rc, Weak};")
            .replace("use std::rc::{Weak, Rc};", "use std::sync::{Weak, Arc as Rc};")
            .replace("use std::rc::Rc;", "use std::sync::Arc as Rc;")
            .replace("use std::rc::Weak;", "use std::sync::Weak;")
            .replace("std::rc::Rc::try_unwrap(", &format!("{}arc_try_unwrap_fast(", arc_helper_prefix))
            .replace("std::rc::Rc::get_mut(", &format!("{}arc_get_mut_fast(", arc_helper_prefix))
            .replace("std::rc::Rc::unwrap_or_clone(", &format!("{}arc_unwrap_or_clone_fast(", arc_helper_prefix))
            .replace("std::rc::Rc", "std::sync::Arc")
            .replace("std::rc::Weak", "std::sync::Weak");
        replaced.as_str()
    } else { code };
    let mut copied = 0;
    for (offset, _) in code.match_indices(" + 'static") {
        // Equivalent to JS /(?<!\b(?:Send|Sync)) \+ 'static/g: its word boundary is
        // ASCII, unlike the default Unicode boundary of Rust regex engines.
        let before = &code.as_bytes()[..offset];
        let synced = (before.ends_with(b"Sync") || before.ends_with(b"Send"))
            && (before.len() == 4 || !purust_rust_word(before[before.len() - 5]));
        if !synced {
            result.push_str(&code[copied..offset]);
            result.push_str(" + Send + Sync + 'static");
            copied = offset + " + 'static".len();
        }
    }
    result.push_str(&code[copied..]);
}

fn purust_threaded_rust_impl(source: &str) -> String {
    purust_map_rust_code(source, |code, result| purust_thread_ownership(code, "purust_core::", result))
}

pub fn Purust_Threading_threadedRust(source: String) -> String {
    purust_threaded_rust_impl(&source)
}

fn purust_is_simple_ident(s: &str) -> bool {
    !s.is_empty() && s.bytes().all(purust_rust_word)
}

fn purust_is_perceus_target(mod_key: &str, perceus_set: &std::collections::HashSet<&str>, raw: &str) -> bool {
    let t = raw.trim();
    let t = t.strip_prefix("super::").unwrap_or(t);
    if let Some(rest) = t.strip_prefix("Purs_") {
        if let Some(sep) = rest.find("::") {
            let m = &rest[..sep];
            let ty = rest[sep + 2..].trim();
            if purust_is_simple_ident(m) && purust_is_simple_ident(ty) {
                let mut key = String::with_capacity(m.len() + 2 + ty.len());
                key.push_str(m); key.push_str("::"); key.push_str(ty);
                return perceus_set.contains(key.as_str());
            }
        }
        return false;
    }
    let ty = if let Some(rest) = t.strip_prefix("crate::") { rest.trim() }
        else if let Some(rest) = t.strip_prefix("self::") { rest.trim() }
        else { t };
    if purust_is_simple_ident(ty) {
        let mut key = String::with_capacity(mod_key.len() + 2 + ty.len());
        key.push_str(mod_key); key.push_str("::"); key.push_str(ty);
        return perceus_set.contains(key.as_str());
    }
    false
}

fn purust_rewrite_adt_new_calls(code: &str) -> String {
    const NEEDLE: &str = "std::rc::Rc::new(";
    if !code.contains(NEEDLE) { return code.to_owned(); }
    const KEEP_PREFIXES: [&str; 12] = [
        "::Shared(", "Value::Class(", "Value::ClassShared(", "PurustShared::from_rc(",
        "Value::Array(", "Value::IntArray(", "Value::Int32Array(",
        "Value::NumberArray(", "Value::Float32Array(", "Value::NativeRecord(", "Value::NativeArray(",
        "PurustSTBuf::Boxed(",
    ];
    const KEEP_ARGS: [&str; 3] = ["std::vec::Vec", "vec!", "Vec::"];
    let mut out = String::with_capacity(code.len() + 64);
    let mut pos = 0usize;
    while let Some(rel) = code[pos..].find(NEEDLE) {
        let idx = pos + rel;
        out.push_str(&code[pos..idx]);
        let before = &code[idx.saturating_sub(24)..idx];
        let after = &code[idx + NEEDLE.len()..];
        let keep = KEEP_PREFIXES.iter().any(|p| before.ends_with(p))
            || KEEP_ARGS.iter().any(|a| after.starts_with(a));
        if keep { out.push_str(NEEDLE); } else { out.push_str("purust_core::adt_new("); }
        pos = idx + NEEDLE.len();
    }
    out.push_str(&code[pos..]);
    out
}

fn purust_extract_explicit_rc_new_target(after: &str) -> Option<String> {
    let s = after.trim_start();
    let (prefix, rest) = if let Some(r) = s.strip_prefix("super::") { ("super::", r) }
        else if let Some(r) = s.strip_prefix("crate::") { ("crate::", r) }
        else if let Some(r) = s.strip_prefix("self::") { ("self::", r) }
        else { ("", s) };
    let has_ctor_follow = |tail: &str| tail.starts_with("::") || tail.trim_start().starts_with('{');
    if let Some(after_purs) = rest.strip_prefix("Purs_") {
        let sep = after_purs.find("::")?;
        let m = &after_purs[..sep];
        if !purust_is_simple_ident(m) { return None; }
        let after_mod = &after_purs[sep + 2..];
        let ty_len = after_mod.bytes().take_while(|b| b.is_ascii_alphanumeric() || *b == b'_').count();
        if ty_len == 0 { return None; }
        let ty = &after_mod[..ty_len];
        if !has_ctor_follow(&after_mod[ty_len..]) { return None; }
        let mut out = String::with_capacity(prefix.len() + 5 + m.len() + 2 + ty.len());
        out.push_str(prefix); out.push_str("Purs_"); out.push_str(m); out.push_str("::"); out.push_str(ty);
        return Some(out);
    }
    let ty_len = rest.bytes().take_while(|b| b.is_ascii_alphanumeric() || *b == b'_').count();
    if ty_len == 0 { return None; }
    let ty = &rest[..ty_len];
    if !has_ctor_follow(&rest[ty_len..]) { return None; }
    let mut out = String::with_capacity(prefix.len() + ty.len());
    out.push_str(prefix); out.push_str(ty);
    Some(out)
}

fn purust_rewrite_perceus_adt_new_calls(
    mod_key: &str,
    perceus_set: &std::collections::HashSet<&str>,
    code: &str,
) -> String {
    const NEEDLE: &str = "std::rc::Rc::new(";
    if !code.contains(NEEDLE) { return code.to_owned(); }
    const KEEP_PREFIXES: [&str; 12] = [
        "::Shared(", "Value::Class(", "Value::ClassShared(", "PurustShared::from_rc(",
        "Value::Array(", "Value::IntArray(", "Value::Int32Array(",
        "Value::NumberArray(", "Value::Float32Array(", "Value::NativeRecord(", "Value::NativeArray(",
        "PurustSTBuf::Boxed(",
    ];
    let mut out = String::with_capacity(code.len() + 64);
    let mut pos = 0usize;
    while let Some(rel) = code[pos..].find(NEEDLE) {
        let idx = pos + rel;
        out.push_str(&code[pos..idx]);
        let before = &code[idx.saturating_sub(24)..idx];
        let after = &code[idx + NEEDLE.len()..];
        let keep_prefix = KEEP_PREFIXES.iter().any(|p| before.ends_with(p));
        let use_perceus = if keep_prefix {
            false
        } else if let Some(target) = purust_extract_explicit_rc_new_target(after) {
            purust_is_perceus_target(mod_key, perceus_set, &target)
        } else {
            false
        };
        if use_perceus { out.push_str("purust_core::adt_new("); } else { out.push_str(NEEDLE); }
        pos = idx + NEEDLE.len();
    }
    out.push_str(&code[pos..]);
    out
}

fn purust_rewrite_const_once_cells(code: &str) -> String {
    const HEAD: &str = "std::thread_local! { static __PURUST_CONST_";
    if !code.contains(HEAD) { return code.to_owned(); }
    let mut out = String::with_capacity(code.len() + 128);
    let mut pos = 0usize;
    while let Some(rel) = code[pos..].find(HEAD) {
        let idx = pos + rel;
        out.push_str(&code[pos..idx]);
        let kind_start = idx + HEAD.len();
        let kind = if code[kind_start..].starts_with("CTOR: std::cell::OnceCell<") { Some("CTOR") }
            else if code[kind_start..].starts_with("REC: std::cell::OnceCell<") { Some("REC") }
            else { None };
        let Some(kind) = kind else {
            out.push_str(HEAD);
            pos = kind_start;
            continue;
        };
        let cell_name = if kind == "CTOR" { "__PURUST_CONST_CTOR" } else { "__PURUST_CONST_REC" };
        let ty_start = kind_start + kind.len() + ": std::cell::OnceCell<".len();
        let mid = format!("> = const {{ std::cell::OnceCell::new() }}; }} {}.with(|__slot| __slot.get_or_init(|| {{ ", cell_name);
        let Some(mid_rel) = code[ty_start..].find(&mid) else {
            out.push_str(HEAD);
            pos = kind_start;
            continue;
        };
        let ty = &code[ty_start..ty_start + mid_rel];
        if ty.contains('\n') {
            out.push_str(HEAD);
            pos = kind_start;
            continue;
        }
        let expr_start = ty_start + mid_rel + mid.len();
        let bytes = code.as_bytes();
        let mut depth = 1usize;
        let mut i = expr_start;
        while i < bytes.len() && depth > 0 {
            if bytes[i] == b'"' {
                i += 1;
                while i < bytes.len() {
                    if bytes[i] == b'\\' { i += 2; }
                    else if bytes[i] == b'"' { i += 1; break; }
                    else { i += 1; }
                }
                continue;
            }
            if bytes[i] == b'\'' {
                if let Some(end) = purust_match_char_literal(code, i) {
                    i = end;
                    continue;
                }
            }
            if bytes[i] == b'{' { depth += 1; }
            else if bytes[i] == b'}' { depth -= 1; }
            if depth > 0 { i += 1; }
        }
        const TAIL: &str = "}).clone())";
        if depth != 0 || !code[i..].starts_with(TAIL) {
            out.push_str(HEAD);
            pos = kind_start;
            continue;
        }
        let expr = purust_rewrite_const_once_cells(&code[expr_start..i]);
        out.push_str("static ");
        out.push_str(cell_name);
        out.push_str(": std::sync::OnceLock<");
        out.push_str(ty);
        out.push_str("> = std::sync::OnceLock::new(); ");
        out.push_str(cell_name);
        out.push_str(".get_or_init(|| purust_core::module_values::with_immortal_heap(|| { let __v = { ");
        out.push_str(&expr);
        out.push_str(" }; purust_core::PurustFreeze::freeze_immortal(&__v); __v })).clone()");
        pos = i + TAIL.len();
    }
    out.push_str(&code[pos..]);
    out
}

fn purust_is_freezable_cell_type(ty: &str) -> bool {
    if let Some(inner) = ty.strip_prefix("perceus_ptr::PerceusPtr<").and_then(|r| r.strip_suffix('>')) {
        return !inner.contains('<') && !inner.contains('\n');
    }
    if ty == "purust_core::Value" || ty == "purust_core::PursString" || ty == "purust_core::PurustRecord" {
        return true;
    }
    if let Some(rest) = ty.strip_prefix("purust_core::Record_") {
        return purust_is_simple_ident(rest);
    }
    false
}

fn purust_transform_generated_perceus(
    mod_key: &str,
    perceus_set: &std::collections::HashSet<&str>,
    rewrite_new: bool,
    code: &str,
    out_buf: &mut String,
) {
    let mut s = code.to_owned();
    for (src_marker, dst_marker) in [
        ("purust_core::purust_impl_adt!(", "purust_core::purust_impl_perceus_adt!("),
        ("purust_core::purust_impl_arena_adt!(", "purust_core::purust_impl_perceus_arena_adt!("),
    ] {
        if s.contains(src_marker) {
            let mut next = String::with_capacity(s.len() + 64);
            let mut pos = 0usize;
            while let Some(rel) = s[pos..].find(src_marker) {
                let idx = pos + rel;
                next.push_str(&s[pos..idx]);
                let start = idx + src_marker.len();
                if let Some(end_rel) = s[start..].find(");") {
                    let ty = s[start..start + end_rel].trim();
                    let mut key = String::with_capacity(mod_key.len() + 2 + ty.len());
                    key.push_str(mod_key); key.push_str("::"); key.push_str(ty);
                    if purust_is_simple_ident(ty) && perceus_set.contains(key.as_str()) {
                        next.push_str(dst_marker);
                        next.push_str(ty);
                        next.push_str(");");
                    } else {
                        next.push_str(&s[idx..start + end_rel + 2]);
                    }
                    pos = start + end_rel + 2;
                } else {
                    next.push_str(src_marker);
                    pos = start;
                }
            }
            next.push_str(&s[pos..]);
            s = next;
        }
    }
    if s.contains("std::rc::Rc<") {
        const M: &str = "std::rc::Rc<";
        let mut next = String::with_capacity(s.len() + 128);
        let mut pos = 0usize;
        while let Some(rel) = s[pos..].find(M) {
            let idx = pos + rel;
            next.push_str(&s[pos..idx]);
            let start = idx + M.len();
            if let Some(end_rel) = s[start..].find('>') {
                let inner = &s[start..start + end_rel];
                if !inner.contains('<') && !inner.contains('\n') && purust_is_perceus_target(mod_key, perceus_set, inner) {
                    next.push_str("perceus_ptr::PerceusPtr<");
                    next.push_str(inner);
                    next.push('>');
                    pos = start + end_rel + 1;
                    continue;
                }
            }
            next.push_str(M);
            pos = start;
        }
        next.push_str(&s[pos..]);
        s = next;
    }
    for (needle, repl) in [
        (".unwrap_class_shared::<", ".unwrap_class_perceus::<"),
        (".into_class_shared::<", ".into_class_perceus::<"),
    ] {
        if s.contains(needle) {
            let mut next = String::with_capacity(s.len() + 64);
            let mut pos = 0usize;
            while let Some(rel) = s[pos..].find(needle) {
                let idx = pos + rel;
                next.push_str(&s[pos..idx]);
                let start = idx + needle.len();
                if let Some(end_rel) = s[start..].find('>') {
                    let inner = &s[start..start + end_rel];
                    if !inner.contains('<') && !inner.contains('\n') && purust_is_perceus_target(mod_key, perceus_set, inner) {
                        next.push_str(repl);
                        next.push_str(inner);
                        next.push('>');
                        pos = start + end_rel + 1;
                        continue;
                    }
                }
                next.push_str(needle);
                pos = start;
            }
            next.push_str(&s[pos..]);
            s = next;
        }
    }
    if rewrite_new {
        s = purust_rewrite_adt_new_calls(&s);
    } else {
        s = purust_rewrite_perceus_adt_new_calls(mod_key, perceus_set, &s);
    }
    if s.contains("std::thread_local!") {
        const TL_HEAD: &str = "std::thread_local! { static ";
        if s.contains(TL_HEAD) {
            let mut next = String::with_capacity(s.len() + 64);
            let mut pos = 0usize;
            while let Some(rel) = s[pos..].find(TL_HEAD) {
                let idx = pos + rel;
                next.push_str(&s[pos..idx]);
                let name_start = idx + TL_HEAD.len();
                let matched = (|| {
                    let colon = name_start + s[name_start..].find(": perceus_ptr::PerceusPtr<")?;
                    let cell_name = &s[name_start..colon];
                    if !purust_is_simple_ident(cell_name) { return None; }
                    let ty_start = colon + ": perceus_ptr::PerceusPtr<".len();
                    let ty_end = ty_start + s[ty_start..].find("> = purust_core::adt_new(")?;
                    let ty = &s[ty_start..ty_end];
                    if ty.contains('<') || ty.contains('\n') { return None; }
                    let expr_start = ty_end + "> = purust_core::adt_new(".len();
                    let expr_end = expr_start + s[expr_start..].find("); }")?;
                    let expr = &s[expr_start..expr_end];
                    if expr.contains(';') || expr.contains('\n') { return None; }
                    let after_brace = expr_end + "); }".len();
                    let trimmed_off = s[after_brace..].bytes().take_while(|b| b.is_ascii_whitespace()).count();
                    let with_start = after_brace + trimmed_off;
                    let with_tail = format!("{}.with(std::rc::Rc::clone)", cell_name);
                    if !s[with_start..].starts_with(&with_tail) { return None; }
                    Some((cell_name, ty, expr, with_start + with_tail.len()))
                })();
                if let Some((cell_name, ty, expr, end_pos)) = matched {
                    next.push_str("static ");
                    next.push_str(cell_name);
                    next.push_str(": std::sync::OnceLock<perceus_ptr::PerceusPtr<");
                    next.push_str(ty);
                    next.push_str(">> = std::sync::OnceLock::new(); ");
                    next.push_str(cell_name);
                    next.push_str(".get_or_init(|| purust_core::module_values::with_immortal_heap(|| perceus_ptr::PerceusPtr::new_immortal(");
                    next.push_str(expr);
                    next.push_str("))).clone()");
                    pos = end_pos;
                } else {
                    next.push_str(TL_HEAD);
                    pos = name_start;
                }
            }
            next.push_str(&s[pos..]);
            s = next;
        }
        const BOX_HEAD: &str = "std::thread_local! { static __PURUST_BOXED: [purust_core::Value; ";
        const BOX_TAIL: &str = " ]; } __PURUST_BOXED.with(|arr| arr[self as usize].clone())";
        if s.contains(BOX_HEAD) {
            let mut next = String::with_capacity(s.len() + 64);
            let mut pos = 0usize;
            while let Some(rel) = s[pos..].find(BOX_HEAD) {
                let idx = pos + rel;
                next.push_str(&s[pos..idx]);
                let cnt_start = idx + BOX_HEAD.len();
                let matched = (|| {
                    let cnt_end = cnt_start + s[cnt_start..].find("] = [ ")?;
                    let cnt = &s[cnt_start..cnt_end];
                    let items_start = cnt_end + "] = [ ".len();
                    let items_end = items_start + s[items_start..].find(BOX_TAIL)?;
                    Some((cnt, &s[items_start..items_end], items_end + BOX_TAIL.len()))
                })();
                if let Some((cnt, items, end_pos)) = matched {
                    next.push_str("static __PURUST_BOXED: std::sync::OnceLock<[purust_core::Value; ");
                    next.push_str(cnt);
                    next.push_str("]> = std::sync::OnceLock::new(); __PURUST_BOXED.get_or_init(|| purust_core::module_values::with_immortal_heap(|| [ ");
                    next.push_str(&items.replace("purust_core::adt_new(", "purust_core::adt_immortal("));
                    next.push_str(" ]))[self as usize].clone()");
                    pos = end_pos;
                } else {
                    next.push_str(BOX_HEAD);
                    pos = cnt_start;
                }
            }
            next.push_str(&s[pos..]);
            s = next;
        }
    }
    if s.contains("static __PURUST_MODULE_VALUE: purust_core::module_values::Cell<") {
        const MV_HEAD: &str = "static __PURUST_MODULE_VALUE: purust_core::module_values::Cell<";
        const MV_MID: &str = "> = purust_core::module_values::Cell::new();\nlet slot = &__PURUST_MODULE_VALUE;\n";
        let mut next = String::with_capacity(s.len() + 64);
        let mut pos = 0usize;
        while let Some(rel) = s[pos..].find(MV_HEAD) {
            let idx = pos + rel;
            next.push_str(&s[pos..idx]);
            let ty_start = idx + MV_HEAD.len();
            if let Some(mid_rel) = s[ty_start..].find(MV_MID) {
                let ty = &s[ty_start..ty_start + mid_rel];
                let line_start = ty_start + mid_rel + MV_MID.len();
                let line_end = s[line_start..].find('\n').map(|r| line_start + r).unwrap_or(s.len());
                let line = &s[line_start..line_end];
                if !ty.contains('\n') && purust_is_freezable_cell_type(ty) {
                    if let Some(get_rel) = line.find("slot.get_or_init(") {
                        next.push_str(&s[idx..line_start + get_rel]);
                        next.push_str("slot.get_or_init_immortal(");
                        pos = line_start + get_rel + "slot.get_or_init(".len();
                        continue;
                    }
                }
            }
            next.push_str(MV_HEAD);
            pos = ty_start;
        }
        next.push_str(&s[pos..]);
        s = next;
    }
    if s.contains("std::rc::Rc::") {
        s = s.replace(".with(std::rc::Rc::clone)", ".with(purust_core::adt_clone)")
            .replace("std::rc::Rc::clone(", "purust_core::adt_clone(")
            .replace("std::rc::Rc::make_mut(", "purust_core::adt_make_mut(")
            .replace("std::rc::Rc::strong_count(", "purust_core::adt_strong_count(")
            .replace("std::rc::Rc::ptr_eq(", "purust_core::adt_ptr_eq(");
    }
    purust_thread_ownership(&s, "purust_core::", out_buf);
}

fn purust_find_line_marker(source: &str, line: &str) -> Option<usize> {
    if source.starts_with(line) && source.as_bytes().get(line.len()) == Some(&b'\n') {
        return Some(0);
    }
    let mut needle = String::with_capacity(line.len() + 2);
    needle.push('\n');
    needle.push_str(line);
    needle.push('\n');
    source.find(&needle).map(|i| i + 1)
}

fn purust_split_user_ffi(source: &str) -> (&str, &str, &str) {
    if let Some(start) = purust_find_line_marker(source, "mod __purust_ffi {") {
        const END_M: &str = "\n} // __purust_ffi_end";
        if let Some(rel) = source[start..].find(END_M) {
            let end = start + rel + END_M.len();
            return (&source[..start], &source[start..end], &source[end..]);
        }
    }
    if let Some(start) = purust_find_line_marker(source, "// __PURUST_FFI_BEGIN__") {
        const END_M: &str = "\n// __PURUST_FFI_END__";
        if let Some(rel) = source[start..].find(END_M) {
            let end = start + rel + END_M.len();
            return (&source[..start], &source[start..end], &source[end..]);
        }
    }
    (source, "", "")
}

pub fn Purust_Threading_threadedModuleRust(
    mod_key: String,
    perceus_types_val: Value,
    upgrade_ffi_rc: bool,
    source: String,
) -> String {
    let arr = perceus_types_val.unwrap_array();
    if arr.is_empty() {
        return purust_threaded_rust_impl(&source);
    }
    let perceus_set: std::collections::HashSet<&str> = arr.iter().map(|v| v.unwrap_string_ref()).collect();
    let (pre_ffi, user_ffi, post_ffi) = purust_split_user_ffi(&source);
    let mut out = String::with_capacity(source.len() + 256);
    let pre_mapped = purust_map_rust_code(pre_ffi, |code, res| {
        purust_transform_generated_perceus(&mod_key, &perceus_set, true, code, res);
    });
    out.push_str(&purust_rewrite_const_once_cells(&pre_mapped));
    if !user_ffi.is_empty() {
        out.push_str(&purust_map_rust_code(user_ffi, |code, res| {
            if !upgrade_ffi_rc {
                purust_thread_ownership(code, "purust_core::", res);
            } else if code.contains("use std::rc::Rc;") {
                let upgraded = code.replace("use std::rc::Rc;", "use ::perceus_ptr::PerceusPtr as Rc;");
                purust_transform_generated_perceus(&mod_key, &perceus_set, false, &upgraded, res);
            } else {
                purust_transform_generated_perceus(&mod_key, &perceus_set, false, code, res);
            }
        }));
    }
    if !post_ffi.is_empty() {
        let post_mapped = purust_map_rust_code(post_ffi, |code, res| {
            purust_transform_generated_perceus(&mod_key, &perceus_set, false, code, res);
        });
        out.push_str(&purust_rewrite_const_once_cells(&post_mapped));
    }
    out
}

const THREADED_FUNC_ADAPTERS_STORAGE: &str = concat!(
    "    const SHARDS: usize = 64;\n",
    "    #[repr(align(64))]\n",
    "    struct AdapterShard {\n",
    "        count: std::sync::atomic::AtomicUsize,\n",
    "        map: std::sync::RwLock<HashMap<usize, std::boxed::Box<dyn std::any::Any + Send + Sync>>>,\n",
    "    }\n",
    "    static GLOBAL_COUNT: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);\n",
    "    static TABLE: std::sync::OnceLock<std::boxed::Box<[AdapterShard; SHARDS]>> = std::sync::OnceLock::new();\n",
    "    #[inline(always)]\n",
    "    fn shard_idx(ptr: usize) -> usize {\n",
    "        ((ptr >> 5).wrapping_mul(0x9e37_79b9_7f4a_7c15usize)) & (SHARDS - 1)\n",
    "    }\n",
    "    #[inline]\n",
    "    fn table() -> &'static [AdapterShard; SHARDS] {\n",
    "        TABLE.get_or_init(|| {\n",
    "            std::boxed::Box::new(std::array::from_fn(|_| AdapterShard {\n",
    "                count: std::sync::atomic::AtomicUsize::new(0),\n",
    "                map: std::sync::RwLock::new(HashMap::new()),\n",
    "            }))\n",
    "        })\n",
    "    }\n",
    "    #[inline]\n",
    "    pub fn insert(ptr: usize, orig: std::boxed::Box<dyn std::any::Any + Send + Sync>) {\n",
    "        let shard = &table()[shard_idx(ptr)];\n",
    "        let old = if let Ok(mut map) = shard.map.write() {\n",
    "            let prev = map.insert(ptr, orig);\n",
    "            if prev.is_none() {\n",
    "                shard.count.fetch_add(1, std::sync::atomic::Ordering::Release);\n",
    "                GLOBAL_COUNT.fetch_add(1, std::sync::atomic::Ordering::Release);\n",
    "            }\n",
    "            prev\n",
    "        } else {\n",
    "            None\n",
    "        };\n",
    "        drop(old);\n",
    "    }\n",
    "    #[inline]\n",
    "    pub fn get_cloned<F: Clone + Send + Sync + 'static>(ptr: usize) -> Option<F> {\n",
    "        if GLOBAL_COUNT.load(std::sync::atomic::Ordering::Acquire) == 0 {\n",
    "            return None;\n",
    "        }\n",
    "        let shard = &table()[shard_idx(ptr)];\n",
    "        if shard.count.load(std::sync::atomic::Ordering::Acquire) == 0 {\n",
    "            return None;\n",
    "        }\n",
    "        let map = shard.map.read().ok()?;\n",
    "        map.get(&ptr).and_then(|b| b.downcast_ref::<F>()).cloned()\n",
    "    }\n",
    "    #[inline]\n",
    "    pub fn remove(ptr: usize) {\n",
    "        if GLOBAL_COUNT.load(std::sync::atomic::Ordering::Acquire) == 0 {\n",
    "            return;\n",
    "        }\n",
    "        let shard = &table()[shard_idx(ptr)];\n",
    "        if shard.count.load(std::sync::atomic::Ordering::Acquire) == 0 {\n",
    "            return;\n",
    "        }\n",
    "        let removed = if let Ok(mut map) = shard.map.write() {\n",
    "            let prev = map.remove(&ptr);\n",
    "            if prev.is_some() {\n",
    "                GLOBAL_COUNT.fetch_sub(1, std::sync::atomic::Ordering::Release);\n",
    "                shard.count.fetch_sub(1, std::sync::atomic::Ordering::Release);\n",
    "            }\n",
    "            prev\n",
    "        } else {\n",
    "            None\n",
    "        };\n",
    "        drop(removed);\n",
    "    }",
);

fn purust_rewrite_threaded_func_adapters(source: String) -> String {
    let start_marker = "    // __PURUST_FUNC_ADAPTERS_STORAGE_BEGIN__\n";
    let end_marker = "    // __PURUST_FUNC_ADAPTERS_STORAGE_END__";
    if let Some(start_idx) = source.find(start_marker) {
        if let Some(rel_end) = source[start_idx + start_marker.len()..].find(end_marker) {
            let end_idx = start_idx + start_marker.len() + rel_end + end_marker.len();
            let mut out = String::with_capacity(source.len() + 256);
            out.push_str(&source[..start_idx]);
            out.push_str(THREADED_FUNC_ADAPTERS_STORAGE);
            out.push('\n');
            out.push_str(&source[end_idx..]);
            return out;
        }
    }
    source
}

pub fn Purust_Threading_threadedPrelude(source: String) -> String {
    let rewritten = purust_map_rust_code(&source, |code, result| {
        let mut owned = String::with_capacity(code.len());
        purust_thread_ownership(code, "crate::", &mut owned);
        result.push_str(&owned.replace(") -> R>),", ") -> R + Send + Sync>),")
            .replace("dyn std::any::Any>", "dyn std::any::Any + Send + Sync>")
            .replace(
                "std::thread_local! { static EMPTY: UnknownType = Value::Array(std::sync::Arc::new(Vec::new())); }",
                "std::thread_local! { static EMPTY: UnknownType = crate::module_values::with_immortal_heap(|| Value::Array(std::sync::Arc::new(Vec::new()))); }",
            ));
    });
    purust_rewrite_threaded_func_adapters(rewritten)
}

pub fn Purust_Threading_rustModules(source: String) -> Value {
    let mut modules = Vec::new();
    let mut seen = std::collections::HashSet::new();
    // Import discovery does not build an unused copy of all protected spans.
    purust_visit_rust_code(&source, |start, end| {
        let code = &source[start..end];
        let bytes = code.as_bytes();
        for (offset, _) in code.match_indices("Purs_") {
            if offset > 0 && purust_rust_word(bytes[offset - 1]) { continue; }
            let first = offset + 5;
            if !bytes.get(first).is_some_and(|b| b.is_ascii_alphabetic() || *b == b'_') { continue; }
            let mut last = first + 1;
            while last < bytes.len() && purust_rust_word(bytes[last]) { last += 1; }
            if bytes.get(last..last + 2) == Some(b"::") {
                let name = &code[first..last];
                if seen.insert(name.to_owned()) { modules.push(Value::String(name.to_owned())); }
            }
        }
    });
    mk_array(modules)
}

pub fn Purust_Threading_directRustDeps(allowed_val: Value, source: String) -> Value {
    let allowed_arr = allowed_val.unwrap_array();
    let allowed: std::collections::HashSet<String> = allowed_arr.iter().map(|v| v.unwrap_string_ref().to_owned()).collect();
    let mut found: std::collections::BTreeSet<String> = std::collections::BTreeSet::new();
    let bytes = source.as_bytes();
    let n = bytes.len();
    let mut i = 0usize;
    while i < n {
        if (i == 0 || bytes[i - 1] == b'\n') && source[i..].starts_with("use Purs_") {
            match source[i..].find('\n') {
                Some(nl) => { i += nl + 1; continue; }
                None => break,
            }
        }
        let b = bytes[i];
        if b.is_ascii_uppercase() && (i == 0 || !purust_rust_word(bytes[i - 1])) {
            let start = i;
            i += 1;
            while i < n && purust_rust_word(bytes[i]) { i += 1; }
            let tok = &source[start..i];
            if let Some(rest) = tok.strip_prefix("Purs_") {
                if bytes.get(i..i + 2) == Some(b"::") && allowed.contains(rest) {
                    found.insert(rest.to_owned());
                }
            } else {
                let mut cur = tok;
                while let Some(idx) = cur.rfind('_') {
                    if idx == 0 { break; }
                    let pref = &cur[..idx];
                    if allowed.contains(pref) {
                        found.insert(pref.to_owned());
                        break;
                    }
                    cur = pref;
                }
            }
        } else {
            i += 1;
        }
    }
    mk_array(found.into_iter().map(Value::String).collect())
}

pub fn Purust_Threading_scanPurustCoreUsageRaw(sources_val: Value) -> Value {
    let arr = sources_val.unwrap_array();
    let mut structs = std::collections::HashSet::<String>::new();
    let mut gets = std::collections::HashSet::<String>::new();
    let mut borrows = std::collections::HashSet::<String>::new();
    let mut sets = std::collections::HashSet::<String>::new();
    let mut mats = std::collections::HashSet::<String>::new();
    let mut mutated = std::collections::HashSet::<String>::new();
    for v in arr.iter() {
        let src = v.unwrap_string_ref();
        let bytes = src.as_bytes();
        let n = bytes.len();
        let mut i = 0usize;
        while i < n {
            let b = bytes[i];
            if b == b'.' {
                let rem = &src[i + 1..];
                if rem.starts_with("get_") {
                    let mut j = i + 5;
                    while j < n && purust_rust_word(bytes[j]) { j += 1; }
                    if j > i + 5 && j < n && bytes[j] == b'(' { gets.insert(src[i + 5..j].to_owned()); }
                    i = j; continue;
                } else if rem.starts_with("set_") {
                    let mut j = i + 5;
                    while j < n && purust_rust_word(bytes[j]) { j += 1; }
                    if j > i + 5 && j < n && bytes[j] == b'(' { sets.insert(src[i + 5..j].to_owned()); }
                    i = j; continue;
                } else if rem.starts_with("__purust_borrow_") {
                    let mut j = i + 17;
                    while j < n && purust_rust_word(bytes[j]) { j += 1; }
                    if j > i + 17 && j < n && bytes[j] == b'(' {
                        let nm = src[i + 17..j].strip_suffix("_slow").unwrap_or(&src[i + 17..j]);
                        borrows.insert(nm.to_owned());
                    }
                    i = j; continue;
                } else if rem.starts_with("__purust_materialize_") {
                    let mut j = i + 22;
                    while j < n && purust_rust_word(bytes[j]) { j += 1; }
                    if j > i + 22 && j < n && bytes[j] == b'(' { mats.insert(src[i + 22..j].to_owned()); }
                    i = j; continue;
                }
                i += 1;
            } else if (b == b'R' || b == b'T' || b == b'C') && (i == 0 || !purust_rust_word(bytes[i - 1])) {
                if b == b'R' && src[i..].starts_with("Record_") {
                    let mut j = i + 7;
                    while j < n && purust_rust_word(bytes[j]) { j += 1; }
                    if j > i + 7 {
                        let nm = &src[i..j];
                        structs.insert(nm.to_owned());
                        if src[j..].starts_with("::make_mut_in_value(") {
                            mutated.insert(nm.to_owned());
                        }
                    }
                    i = j; continue;
                } else if b == b'T' && src[i..].starts_with("TypedRecord_") {
                    let mut j = i + 12;
                    while j < n && purust_rust_word(bytes[j]) { j += 1; }
                    if j > i + 12 {
                        let nm = &src[i..j];
                        structs.insert(nm.to_owned());
                        if src[j..].starts_with("::make_mut_in_value(") {
                            mutated.insert(nm.to_owned());
                        }
                    }
                    i = j; continue;
                } else if b == b'C' && src[i..].starts_with("ClosedRecord_a") && (i + 14 == n || !purust_rust_word(bytes[i + 14])) {
                    structs.insert("ClosedRecord_a".to_owned());
                    if src[i + 14..].starts_with("::make_mut_in_value(") {
                        mutated.insert("ClosedRecord_a".to_owned());
                    }
                    i += 14; continue;
                }
                i += 1;
            } else {
                i += 1;
            }
        }
    }
    let mut out = Vec::new();
    for k in structs { out.push(Value::String(format!("S:{}", k))); }
    for k in gets { out.push(Value::String(format!("G:{}", k))); }
    for k in borrows { out.push(Value::String(format!("B:{}", k))); }
    for k in sets { out.push(Value::String(format!("W:{}", k))); }
    for k in mats { out.push(Value::String(format!("M:{}", k))); }
    for k in mutated { out.push(Value::String(format!("U:{}", k))); }
    mk_array(out)
}
