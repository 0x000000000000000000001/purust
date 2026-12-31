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
    const KEEP_PREFIXES: [&str; 13] = [
        "::Shared(", "Value::Class(", "Value::ClassShared(", "PurustShared::from_rc(",
        "Value::Array(", "Value::ByteArray(", "Value::IntArray(", "Value::Int32Array(",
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
    const KEEP_PREFIXES: [&str; 13] = [
        "::Shared(", "Value::Class(", "Value::ClassShared(", "PurustShared::from_rc(",
        "Value::Array(", "Value::ByteArray(", "Value::IntArray(", "Value::Int32Array(",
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
        (".borrow_class_shared::<", ".borrow_class_perceus::<"),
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
    rewritten
        .replace("/*__PURUST_FN_SS__*/", " + Send + Sync")
        .replace("/*__PURUST_THREADED_ONLY_START__\n", "")
        .replace("__PURUST_THREADED_ONLY_END__*/\n", "")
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
                        if src[j..].starts_with("::make_mut_in_value(") || (src[j..].starts_with("::try_unique_mut_in_value(") && !src[j..].starts_with("::try_unique_mut_in_value(&mut __purust_dm")) {
                            mutated.insert(nm.to_owned());
                        }
                        if src[j..].starts_with("::into_perceus_from_value(") {
                            mats.insert(nm.to_owned());
                        }
                    }
                    i = j; continue;
                } else if b == b'T' && src[i..].starts_with("TypedRecord_") {
                    let mut j = i + 12;
                    while j < n && purust_rust_word(bytes[j]) { j += 1; }
                    if j > i + 12 {
                        let nm = &src[i..j];
                        structs.insert(nm.to_owned());
                        if src[j..].starts_with("::make_mut_in_value(") || (src[j..].starts_with("::try_unique_mut_in_value(") && !src[j..].starts_with("::try_unique_mut_in_value(&mut __purust_dm")) {
                            mutated.insert(nm.to_owned());
                        }
                        if src[j..].starts_with("::into_perceus_from_value(") {
                            mats.insert(nm.to_owned());
                        }
                    }
                    i = j; continue;
                } else if b == b'C' && src[i..].starts_with("ClosedRecord_a") && (i + 14 == n || !purust_rust_word(bytes[i + 14])) {
                    structs.insert("ClosedRecord_a".to_owned());
                    if src[i + 14..].starts_with("::make_mut_in_value(") || (src[i + 14..].starts_with("::try_unique_mut_in_value(") && !src[i + 14..].starts_with("::try_unique_mut_in_value(&mut __purust_dm")) {
                        mutated.insert("ClosedRecord_a".to_owned());
                    }
                    if src[i + 14..].starts_with("::into_perceus_from_value(") {
                        mats.insert("ClosedRecord_a".to_owned());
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

// --- Item-level Rust FFI reachability & single-threaded dead-item pruning ---

fn purust_strip_comments_and_strings(src: &str) -> String {
    let mut out = vec![b' '; src.len()];
    purust_visit_rust_code(src, |start, end| {
        out[start..end].copy_from_slice(&src.as_bytes()[start..end]);
    });
    unsafe { String::from_utf8_unchecked(out) }
}

fn purust_ident_start(b: u8) -> bool {
    b.is_ascii_alphabetic() || b == b'_'
}

fn purust_skip_ws(bytes: &[u8], mut i: usize) -> usize {
    while i < bytes.len() && bytes[i].is_ascii_whitespace() { i += 1; }
    i
}

fn purust_read_ident(s: &str, i: usize) -> Option<(&str, usize)> {
    let b = s.as_bytes();
    if i >= b.len() || !purust_ident_start(b[i]) { return None; }
    let mut j = i + 1;
    while j < b.len() && purust_rust_word(b[j]) { j += 1; }
    Some((&s[i..j], j))
}

fn purust_skip_pub_vis(s: &str, mut i: usize) -> (bool, usize) {
    let b = s.as_bytes();
    i = purust_skip_ws(b, i);
    if let Some(("pub", after_pub)) = purust_read_ident(s, i) {
        let j = purust_skip_ws(b, after_pub);
        if b.get(j) == Some(&b'(') {
            if let Some(close) = purust_find_matching_delim(s, j, b'(', b')') {
                return (true, purust_skip_ws(b, close + 1));
            }
        }
        return (true, j);
    }
    (false, i)
}

fn purust_find_matching_delim(code: &str, open_pos: usize, open_ch: u8, close_ch: u8) -> Option<usize> {
    let b = code.as_bytes();
    let mut depth = 1usize;
    let mut k = open_pos + 1;
    while k < b.len() && depth > 0 {
        if b[k] == open_ch { depth += 1; }
        else if b[k] == close_ch { depth -= 1; }
        k += 1;
    }
    if depth == 0 { Some(k - 1) } else { None }
}

fn purust_header_ends_with_semi_only(hdr_slice: &str) -> bool {
    let (_, mut i) = purust_skip_pub_vis(hdr_slice, 0);
    let Some((kw, next)) = purust_read_ident(hdr_slice, i) else { return false; };
    match kw {
        "use" | "static" | "type" => true,
        "const" => {
            i = purust_skip_ws(hdr_slice.as_bytes(), next);
            if let Some((w1, n1)) = purust_read_ident(hdr_slice, i) {
                if w1 == "fn" { return false; }
                let (w2, n2) = if w1 == "unsafe" {
                    let j = purust_skip_ws(hdr_slice.as_bytes(), n1);
                    match purust_read_ident(hdr_slice, j) { Some(p) => p, None => return true }
                } else { (w1, n1) };
                if w2 == "fn" { return false; }
                if w2 == "extern" {
                    let j = purust_skip_ws(hdr_slice.as_bytes(), n2);
                    if let Some(("fn", _)) = purust_read_ident(hdr_slice, j) { return false; }
                }
            }
            true
        }
        _ => false,
    }
}

struct PurustRawTopItem {
    text: String,
    code: String,
    header_code: String,
    sig_text: Option<String>,
    inner_attr: bool,
}

fn purust_split_rust_top_items(src: &str) -> Option<Vec<PurustRawTopItem>> {
    if src.trim().is_empty() { return Some(Vec::new()); }
    let code = purust_strip_comments_and_strings(src);
    let cb = code.as_bytes();
    let n = cb.len();
    let mut items = Vec::new();
    let mut i = 0usize;
    loop {
        let start = purust_skip_ws(cb, i);
        if start >= n { break; }
        let mut cur = start;
        let mut is_inner_attr = false;
        while cur < n && cb[cur] == b'#' {
            if cb.get(cur + 1) == Some(&b'!') { is_inner_attr = true; }
            let br = code[cur..].find('[')? + cur;
            let close = purust_find_matching_delim(&code, br, b'[', b']')?;
            let k = close + 1;
            cur = purust_skip_ws(cb, k);
            if is_inner_attr {
                items.push(PurustRawTopItem {
                    text: src[start..k].to_owned(),
                    code: code[start..k].to_owned(),
                    header_code: String::new(),
                    sig_text: None,
                    inner_attr: true,
                });
                i = k;
                break;
            }
        }
        if is_inner_attr { continue; }
        let header_start = cur;
        let hdr_end = (header_start + 128).min(n);
        let mut hdr_end_utf8 = hdr_end;
        while hdr_end_utf8 < n && !code.is_char_boundary(hdr_end_utf8) { hdr_end_utf8 += 1; }
        let ends_with_semi_only = purust_header_ends_with_semi_only(&code[header_start..hdr_end_utf8]);
        let mut brace_depth: i32 = 0;
        let mut paren_depth: i32 = 0;
        let mut bracket_depth: i32 = 0;
        let mut saw_brace = false;
        let mut open_brace_pos: Option<usize> = None;
        while cur < n {
            match cb[cur] {
                b'(' => paren_depth += 1,
                b')' => paren_depth -= 1,
                b'[' => bracket_depth += 1,
                b']' => bracket_depth -= 1,
                b'{' => {
                    if brace_depth == 0 && paren_depth == 0 && bracket_depth == 0 && open_brace_pos.is_none() {
                        open_brace_pos = Some(cur);
                    }
                    brace_depth += 1;
                    saw_brace = true;
                }
                b'}' => {
                    brace_depth -= 1;
                    if brace_depth < 0 { return None; }
                    if !ends_with_semi_only && brace_depth == 0 && paren_depth == 0 && bracket_depth == 0 && saw_brace {
                        cur += 1;
                        break;
                    }
                }
                b';' if brace_depth == 0 && paren_depth == 0 && bracket_depth == 0 => {
                    cur += 1;
                    break;
                }
                _ => {}
            }
            cur += 1;
        }
        if brace_depth != 0 || paren_depth != 0 || bracket_depth != 0 { return None; }
        let header_code = code[header_start..open_brace_pos.unwrap_or(cur)].to_owned();
        let sig_text = open_brace_pos.map(|p| src[start..p].to_owned());
        items.push(PurustRawTopItem {
            text: src[start..cur].to_owned(),
            code: code[start..cur].to_owned(),
            header_code,
            sig_text,
            inner_attr: false,
        });
        i = cur;
    }
    Some(items)
}

fn purust_code_has_threaded_marker(code: &str) -> bool {
    const MARKERS: [&str; 7] = [
        "pub async fn ",
        "purust_core::aff",
        "CancelToken",
        "tokio::",
        "thread::spawn",
        "thread::Builder",
        "rayon::",
    ];
    MARKERS.iter().any(|m| code.contains(m))
}

fn purust_has_word(s: &str, word: &str) -> bool {
    let b = s.as_bytes();
    for (pos, _) in s.match_indices(word) {
        let before_ok = pos == 0 || !purust_rust_word(b[pos - 1]);
        let after = pos + word.len();
        let after_ok = after == b.len() || !purust_rust_word(b[after]);
        if before_ok && after_ok { return true; }
    }
    false
}

fn purust_code_has_non_sync_static(code: &str) -> bool {
    let b = code.as_bytes();
    for (pos, _) in code.match_indices("static") {
        if pos > 0 && purust_rust_word(b[pos - 1]) { continue; }
        let after_st = pos + 6;
        if after_st >= b.len() || !b[after_st].is_ascii_whitespace() { continue; }
        let mut p = purust_skip_ws(b, after_st);
        if let Some(("mut", after_mut)) = purust_read_ident(code, p) {
            if after_mut < b.len() && b[after_mut].is_ascii_whitespace() {
                p = purust_skip_ws(b, after_mut);
            }
        }
        let Some((_, after_name)) = purust_read_ident(code, p) else { continue; };
        p = purust_skip_ws(b, after_name);
        if b.get(p) != Some(&b':') { continue; }
        p = purust_skip_ws(b, p + 1);
        let rest_semi = match code[p..].find(';') {
            Some(s) => &code[p..p + s],
            None => &code[p..],
        };
        let rest_ty = rest_semi.strip_prefix("std::sync::").unwrap_or(rest_semi);
        if let Some(after) = rest_ty.strip_prefix("OnceLock") {
            let t = after.trim_start();
            if t.starts_with('<') && purust_has_word(t, "Rc") {
                for (rpos, _) in t.match_indices("Rc") {
                    let tb = t.as_bytes();
                    if (rpos == 0 || !purust_rust_word(tb[rpos - 1]))
                        && t[rpos + 2..].trim_start().starts_with('<')
                    {
                        return true;
                    }
                }
            }
        } else if let Some(after) = rest_ty.strip_prefix("Mutex") {
            let t = after.trim_start();
            if t.starts_with('<')
                && (purust_has_word(t, "crate::UnknownType") || purust_has_word(t, "purust_core::Value"))
            {
                return true;
            }
        }
    }
    false
}

fn purust_extract_use_names(use_code: &str) -> (Vec<String>, bool) {
    let mut names = Vec::new();
    let mut is_wildcard = false;
    let (_, i) = purust_skip_pub_vis(use_code, 0);
    let body = match purust_read_ident(use_code, i) {
        Some(("use", after_use)) => use_code[after_use..].trim().trim_end_matches(';').trim(),
        _ => return (names, is_wildcard),
    };
    fn walk(s: &str, parent_seg: &str, names: &mut Vec<String>, is_wildcard: &mut bool) {
        if let Some(brace) = s.find('{') {
            if let Some(close) = s.rfind('}') {
                if close > brace {
                    let prefix = s[..brace].trim().trim_end_matches("::").trim();
                    let seg_parent = if !prefix.is_empty() {
                        prefix.rsplit("::").next().unwrap_or("").trim()
                    } else {
                        parent_seg
                    };
                    let mut depth = 0usize;
                    let mut seg_start = brace + 1;
                    let sb = s.as_bytes();
                    for k in brace + 1..=close {
                        let ch = sb[k];
                        if ch == b'{' { depth += 1; }
                        else if ch == b'}' { depth = depth.saturating_sub(1); }
                        if (ch == b',' && depth == 0) || k == close {
                            let seg = s[seg_start..k].trim();
                            if !seg.is_empty() { walk(seg, seg_parent, names, is_wildcard); }
                            seg_start = k + 1;
                        }
                    }
                    return;
                }
            }
        }
        let trimmed = s.trim();
        if let Some(as_pos) = trimmed.rfind(" as ") {
            let alias = trimmed[as_pos + 4..].trim();
            if purust_read_ident(alias, 0).is_some_and(|(w, end)| end == alias.len() && !w.is_empty()) {
                names.push(alias.to_owned());
                return;
            }
        }
        if trimmed.ends_with('*') {
            *is_wildcard = true;
            return;
        }
        let last = trimmed.rsplit("::").next().unwrap_or("").trim();
        if last == "self" {
            if !parent_seg.is_empty()
                && purust_read_ident(parent_seg, 0).is_some_and(|(_, end)| end == parent_seg.len())
                && parent_seg != "self"
                && parent_seg != "crate"
                && parent_seg != "super"
            {
                names.push(parent_seg.to_owned());
            }
            return;
        }
        if purust_read_ident(last, 0).is_some_and(|(_, end)| end == last.len()) {
            names.push(last.to_owned());
        }
    }
    walk(body, "", &mut names, &mut is_wildcard);
    (names, is_wildcard)
}

fn purust_collect_idents(code: &str, exclude: &[String]) -> std::collections::HashSet<String> {
    let mut refs = std::collections::HashSet::new();
    let b = code.as_bytes();
    let mut i = 0usize;
    while i < b.len() {
        if purust_ident_start(b[i]) {
            let start = i;
            i += 1;
            while i < b.len() && purust_rust_word(b[i]) { i += 1; }
            refs.insert(code[start..i].to_owned());
        } else {
            i += 1;
        }
    }
    for d in exclude { refs.remove(d); }
    refs
}

fn purust_collect_purs_refs(code: &str) -> Vec<(String, String)> {
    let mut out = Vec::new();
    let b = code.as_bytes();
    for (pos, _) in code.match_indices("Purs_") {
        if pos > 0 && purust_rust_word(b[pos - 1]) { continue; }
        let m_start = pos + 5;
        let Some((mod_key, after_mod)) = purust_read_ident(code, m_start) else { continue; };
        let sym = if b.get(after_mod..after_mod + 2) == Some(b"::") {
            purust_read_ident(code, after_mod + 2).map(|(s, _)| s.to_owned()).unwrap_or_default()
        } else {
            String::new()
        };
        out.push((mod_key.to_owned(), sym));
    }
    out
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum PurustFfiKind {
    InnerAttr,
    Use,
    Fn,
    Static,
    Const,
    Type,
    Struct,
    Enum,
    Trait,
    Impl,
    Extern,
}

#[derive(Clone)]
struct PurustParsedFfiItem {
    kind: PurustFfiKind,
    defined_names: Vec<String>,
    is_pub: bool,
    is_async: bool,
    fn_name: Option<String>,
    impl_idents: Vec<String>,
    is_wildcard_use: bool,
    refs: std::collections::HashSet<String>,
    purs_refs: Vec<(String, String)>,
    requires_threaded: bool,
    non_sync_static: bool,
    text: String,
    code: String,
    header_code: String,
    sig_text: Option<String>,
}

fn purust_parse_ffi_items(src: &str) -> Option<Vec<PurustParsedFfiItem>> {
    let raw = purust_split_rust_top_items(src)?;
    let mut parsed = Vec::with_capacity(raw.len());
    for it in raw {
        if it.inner_attr {
            parsed.push(PurustParsedFfiItem {
                kind: PurustFfiKind::InnerAttr,
                defined_names: Vec::new(),
                is_pub: true,
                is_async: false,
                fn_name: None,
                impl_idents: Vec::new(),
                is_wildcard_use: false,
                refs: std::collections::HashSet::new(),
                purs_refs: Vec::new(),
                requires_threaded: false,
                non_sync_static: false,
                text: it.text,
                code: it.code,
                header_code: String::new(),
                sig_text: None,
            });
            continue;
        }
        let hdr = it.header_code.trim();
        if hdr.starts_with("macro_rules!") || hdr.starts_with("include!") { return None; }
        let (is_pub, after_pub) = purust_skip_pub_vis(hdr, 0);
        let Some((kw, after_kw)) = purust_read_ident(hdr, after_pub) else { return None; };
        if kw == "mod" {
            let j = purust_skip_ws(hdr.as_bytes(), after_kw);
            if purust_read_ident(hdr, j).is_some() { return None; }
        }
        let mut kind = PurustFfiKind::Extern;
        let mut defined_names = Vec::new();
        let mut is_async = false;
        let mut fn_name = None;
        let mut impl_idents = Vec::new();
        let mut is_wildcard_use = false;

        if kw == "use" {
            kind = PurustFfiKind::Use;
            let (u_names, wc) = purust_extract_use_names(&it.code);
            defined_names = u_names;
            is_wildcard_use = wc;
        } else {
            // Try fn: [pub] [const] [async] [unsafe] [extern ["..."]] fn <name>
            let mut p = after_pub;
            let mut fn_matched = false;
            if let Some(("const", n1)) = purust_read_ident(hdr, p) { p = purust_skip_ws(hdr.as_bytes(), n1); }
            if let Some(("async", n1)) = purust_read_ident(hdr, p) { is_async = true; p = purust_skip_ws(hdr.as_bytes(), n1); }
            if let Some(("unsafe", n1)) = purust_read_ident(hdr, p) { p = purust_skip_ws(hdr.as_bytes(), n1); }
            if let Some(("extern", n1)) = purust_read_ident(hdr, p) {
                p = purust_skip_ws(hdr.as_bytes(), n1);
                // ABI string was replaced with spaces in header_code
            }
            if let Some(("fn", n1)) = purust_read_ident(hdr, p) {
                let n2 = purust_skip_ws(hdr.as_bytes(), n1);
                if let Some((nm, _)) = purust_read_ident(hdr, n2) {
                    kind = PurustFfiKind::Fn;
                    fn_name = Some(nm.to_owned());
                    defined_names.push(nm.to_owned());
                    fn_matched = true;
                }
            }
            if !fn_matched {
                is_async = false;
                match kw {
                    "static" | "const" => {
                        kind = if kw == "static" { PurustFfiKind::Static } else { PurustFfiKind::Const };
                        let mut p2 = purust_skip_ws(hdr.as_bytes(), after_kw);
                        if let Some(("mut", n1)) = purust_read_ident(hdr, p2) {
                            p2 = purust_skip_ws(hdr.as_bytes(), n1);
                        }
                        let (nm, _) = purust_read_ident(hdr, p2)?;
                        defined_names.push(nm.to_owned());
                    }
                    "type" | "struct" | "enum" | "trait" => {
                        kind = match kw {
                            "type" => PurustFfiKind::Type,
                            "struct" => PurustFfiKind::Struct,
                            "enum" => PurustFfiKind::Enum,
                            _ => PurustFfiKind::Trait,
                        };
                        let p2 = purust_skip_ws(hdr.as_bytes(), after_kw);
                        let (nm, _) = purust_read_ident(hdr, p2)?;
                        defined_names.push(nm.to_owned());
                    }
                    "impl" | "unsafe" => {
                        let is_impl = if kw == "impl" {
                            true
                        } else {
                            let p2 = purust_skip_ws(hdr.as_bytes(), after_kw);
                            matches!(purust_read_ident(hdr, p2), Some(("impl", _)))
                        };
                        if !is_impl { return None; }
                        kind = PurustFfiKind::Impl;
                        let hb = hdr.as_bytes();
                        let mut k = 0usize;
                        while k < hb.len() {
                            if hb[k].is_ascii_uppercase() && (k == 0 || !purust_rust_word(hb[k - 1])) {
                                let st = k;
                                k += 1;
                                while k < hb.len() && purust_rust_word(hb[k]) { k += 1; }
                                impl_idents.push(hdr[st..k].to_owned());
                            } else {
                                k += 1;
                            }
                        }
                    }
                    "extern" => {
                        kind = PurustFfiKind::Extern;
                        let cb = it.code.as_bytes();
                        let mut k = 0usize;
                        while k < cb.len() {
                            if purust_ident_start(cb[k]) && (k == 0 || !purust_rust_word(cb[k - 1])) {
                                let Some((w, nk)) = purust_read_ident(&it.code, k) else { k += 1; continue; };
                                if w == "fn" || w == "static" {
                                    let mut p2 = purust_skip_ws(cb, nk);
                                    if let Some(("mut", n1)) = purust_read_ident(&it.code, p2) {
                                        p2 = purust_skip_ws(cb, n1);
                                    }
                                    if let Some((nm, _)) = purust_read_ident(&it.code, p2) {
                                        defined_names.push(nm.to_owned());
                                    }
                                }
                                k = nk;
                            } else {
                                k += 1;
                            }
                        }
                    }
                    _ => return None,
                }
            }
        }

        let refs = purust_collect_idents(&it.code, &defined_names);
        let purs_refs = purust_collect_purs_refs(&it.code);
        let requires_threaded = purust_code_has_threaded_marker(&it.code);
        let non_sync_static = kind == PurustFfiKind::Static && purust_code_has_non_sync_static(&it.code);
        parsed.push(PurustParsedFfiItem {
            kind,
            defined_names,
            is_pub,
            is_async,
            fn_name,
            impl_idents,
            is_wildcard_use,
            refs,
            purs_refs,
            requires_threaded,
            non_sync_static,
            text: it.text,
            code: it.code,
            header_code: it.header_code,
            sig_text: it.sig_text,
        });
    }
    Some(parsed)
}

fn purust_strip_listen_hook_closures(body_code: &str) -> String {
    let mut out = String::with_capacity(body_code.len());
    let b = body_code.as_bytes();
    let mut i = 0usize;
    let mut copied = 0usize;
    while i < b.len() {
        if purust_ident_start(b[i]) && (i == 0 || !purust_rust_word(b[i - 1])) {
            if let Some((w, nk)) = purust_read_ident(body_code, i) {
                if w == "purust_emitter_set_listen_hook" || w == "set_listen_hook" {
                    let p = purust_skip_ws(b, nk);
                    if b.get(p) == Some(&b'(') {
                        if let Some(close) = purust_find_matching_delim(body_code, p, b'(', b')') {
                            out.push_str(&body_code[copied..p + 1]);
                            out.push(')');
                            copied = close + 1;
                            i = close + 1;
                            continue;
                        }
                    }
                }
                i = nk;
                continue;
            }
        }
        i += 1;
    }
    out.push_str(&body_code[copied..]);
    out
}

fn purust_is_pure_lazy_emitter_getter(it: &PurustParsedFfiItem, slot_name: &str) -> bool {
    if it.kind != PurustFfiKind::Fn || it.is_pub || it.is_async { return false; }
    let (Some(fn_name), Some(sig_text)) = (it.fn_name.as_deref(), it.sig_text.as_deref()) else { return false; };
    let sig_code = purust_strip_comments_and_strings(sig_text);
    // fn <fn_name>() -> [std::rc::]Rc<[Purs_Node_EventEmitter::]EventEmitter>
    let mut sig_ok = false;
    if let Some(fn_pos) = sig_code.find("fn ") {
        let rest = sig_code[fn_pos + 3..].trim_start();
        if let Some(after_nm) = rest.strip_prefix(fn_name) {
            let r1 = after_nm.trim_start();
            if let Some(r2) = r1.strip_prefix('(') {
                let r3 = r2.trim_start();
                if let Some(r4) = r3.strip_prefix(')') {
                    let r5 = r4.trim_start();
                    if let Some(r6) = r5.strip_prefix("->") {
                        let ty = r6.trim();
                        let ty = ty.strip_prefix("std::rc::").unwrap_or(ty);
                        if let Some(inner) = ty.strip_prefix("Rc") {
                            let inner = inner.trim_start();
                            if let Some(inner) = inner.strip_prefix('<') {
                                let inner = inner.trim_start();
                                let inner = inner.strip_prefix("Purs_Node_EventEmitter::").unwrap_or(inner);
                                if let Some(after_ee) = inner.strip_prefix("EventEmitter") {
                                    if after_ee.trim_start().starts_with('>') {
                                        sig_ok = true;
                                    }
                                }
                            }
                        }
                    }
                }
            }
        }
    }
    if !sig_ok { return false; }
    let Some(body_start) = it.code.find('{') else { return false; };
    let body_code = &it.code[body_start..];
    // Must call <slot_name>.get_or_init( and EventEmitter::new_native()
    let has_get_or_init = {
        let mut found = false;
        let bb = body_code.as_bytes();
        for (pos, _) in body_code.match_indices(slot_name) {
            if pos > 0 && purust_rust_word(bb[pos - 1]) { continue; }
            let after = pos + slot_name.len();
            if after < bb.len() && purust_rust_word(bb[after]) { continue; }
            let r = body_code[after..].trim_start();
            if let Some(r) = r.strip_prefix('.') {
                if let Some(r) = r.trim_start().strip_prefix("get_or_init") {
                    if r.trim_start().starts_with('(') { found = true; break; }
                }
            }
        }
        found
    };
    if !has_get_or_init { return false; }
    let has_new_native = {
        let mut found = false;
        let bb = body_code.as_bytes();
        for (pos, _) in body_code.match_indices("EventEmitter") {
            if pos > 0 && purust_rust_word(bb[pos - 1]) { continue; }
            let r = body_code[pos + 12..].trim_start();
            if let Some(r) = r.strip_prefix("::") {
                if let Some(r) = r.trim_start().strip_prefix("new_native") {
                    if let Some(r) = r.trim_start().strip_prefix('(') {
                        if r.trim_start().starts_with(')') { found = true; break; }
                    }
                }
            }
        }
        found
    };
    if !has_new_native { return false; }
    let stripped = purust_strip_listen_hook_closures(body_code);
    let sb = stripped.as_bytes();
    let mut k = 0usize;
    while k < sb.len() {
        if purust_ident_start(sb[k]) && (k == 0 || !purust_rust_word(sb[k - 1])) {
            if let Some((w, nk)) = purust_read_ident(&stripped, k) {
                let p = purust_skip_ws(sb, nk);
                if sb.get(p) == Some(&b'(') {
                    const ALLOWED: [&str; 6] = [
                        "get_or_init", "new", "new_native",
                        "purust_emitter_set_listen_hook", "set_listen_hook", "clone",
                    ];
                    if !ALLOWED.contains(&w) { return false; }
                } else if sb.get(p) == Some(&b'!') {
                    return false;
                }
                k = nk;
                continue;
            }
        }
        k += 1;
    }
    true
}

fn purust_is_pure_emit_args(args_code: &str) -> bool {
    if args_code.bytes().any(|c| c == b'{' || c == b'}' || c == b'=') { return false; }
    let b = args_code.as_bytes();
    let mut k = 0usize;
    while k < b.len() {
        if purust_ident_start(b[k]) && (k == 0 || !purust_rust_word(b[k - 1])) {
            if let Some((w, nk)) = purust_read_ident(args_code, k) {
                let p = purust_skip_ws(b, nk);
                if b.get(p) == Some(&b'(') {
                    const ALLOWED: [&str; 10] = [
                        "new", "mk_int", "mk_number", "mk_bool", "mk_char",
                        "mk_string", "mk_array", "to_owned", "into", "clone",
                    ];
                    if !ALLOWED.contains(&w) { return false; }
                } else if b.get(p) == Some(&b'!') {
                    if w != "vec" { return false; }
                }
                k = nk;
                continue;
            }
        }
        k += 1;
    }
    true
}

fn purust_is_stmt_boundary(code: &str, pos: usize) -> bool {
    let b = code.as_bytes();
    let mut k = pos;
    while k > 0 && b[k - 1].is_ascii_whitespace() { k -= 1; }
    k == 0 || matches!(b[k - 1], b'{' | b';' | b'}')
}

fn purust_rebuild_ffi_item(mut item: PurustParsedFfiItem, next_text: String) -> PurustParsedFfiItem {
    let next_code = purust_strip_comments_and_strings(&next_text);
    let refs = purust_collect_idents(&next_code, &item.defined_names);
    let purs_refs = purust_collect_purs_refs(&next_code);
    let requires_threaded = purust_code_has_threaded_marker(&next_code);
    item.text = next_text;
    item.code = next_code;
    item.refs = refs;
    item.purs_refs = purs_refs;
    item.requires_threaded = requires_threaded;
    item
}

fn purust_match_oncelock_emitter_static(code: &str) -> Option<String> {
    let s = code.trim_start();
    let rest = s.strip_prefix("static")?;
    if !rest.starts_with(char::is_whitespace) { return None; }
    let rest = rest.trim_start();
    let (slot, after_slot) = purust_read_ident(rest, 0)?;
    let r = rest[after_slot..].trim_start().strip_prefix(':')?.trim_start();
    let r = r.strip_prefix("std::sync::").unwrap_or(r);
    let r = r.strip_prefix("OnceLock")?.trim_start().strip_prefix('<')?.trim_start();
    let r = r.strip_prefix("std::rc::").unwrap_or(r);
    let r = r.strip_prefix("Rc")?.trim_start().strip_prefix('<')?.trim_start();
    let r = r.strip_prefix("Purs_Node_EventEmitter::").unwrap_or(r);
    let r = r.strip_prefix("EventEmitter")?.trim_start().strip_prefix('>')?.trim_start().strip_prefix('>')?.trim_start();
    let r = r.strip_prefix('=')?.trim_start();
    let r = r.strip_prefix("std::sync::").unwrap_or(r);
    let r = r.strip_prefix("OnceLock::new")?.trim_start().strip_prefix('(')?.trim_start().strip_prefix(')')?.trim_start();
    if r.starts_with(';') { Some(slot.to_owned()) } else { None }
}

fn purust_elide_dead_singleton_emitter_emits(items: Vec<PurustParsedFfiItem>) -> Vec<PurustParsedFfiItem> {
    let mut slot_names = std::collections::HashSet::new();
    for it in &items {
        if it.kind == PurustFfiKind::Static && !it.is_pub && it.non_sync_static {
            if let Some(slot) = purust_match_oncelock_emitter_static(&it.code) {
                slot_names.insert(slot);
            }
        }
    }
    if slot_names.is_empty() { return items; }

    let mut getter_names = std::collections::HashSet::new();
    for slot in &slot_names {
        for it in &items {
            if purust_is_pure_lazy_emitter_getter(it, slot) {
                if let Some(ref fn_nm) = it.fn_name { getter_names.insert(fn_nm.clone()); }
            }
        }
    }

    items.into_iter().map(|it| {
        if it.kind != PurustFfiKind::Fn || it.is_async { return it; }
        let code = &it.code;
        let cb = code.as_bytes();
        let mut ranges: Vec<(usize, usize)> = Vec::new();

        // Pattern A: standalone `[Purs_Node_EventEmitter::]purust_emitter_emit(&getter(), <pure args>);`
        if !getter_names.is_empty() {
            let mut search_from = 0usize;
            while let Some(rel) = code[search_from..].find("purust_emitter_emit") {
                let mut m_start = search_from + rel;
                let after_fn = m_start + "purust_emitter_emit".len();
                if m_start > 0 && purust_rust_word(cb[m_start - 1]) { search_from = after_fn; continue; }
                let pfx = "Purs_Node_EventEmitter::";
                if m_start >= pfx.len() && &code[m_start - pfx.len()..m_start] == pfx {
                    let cand = m_start - pfx.len();
                    if cand == 0 || !purust_rust_word(cb[cand - 1]) { m_start = cand; }
                }
                let open_p = purust_skip_ws(cb, after_fn);
                if cb.get(open_p) != Some(&b'(') || !purust_is_stmt_boundary(code, m_start) {
                    search_from = after_fn; continue;
                }
                let Some(close_p) = purust_find_matching_delim(code, open_p, b'(', b')') else {
                    search_from = after_fn; continue;
                };
                let end = purust_skip_ws(cb, close_p + 1);
                if cb.get(end) != Some(&b';') { search_from = after_fn; continue; }
                let inner = &code[open_p + 1..close_p];
                let Some(comma) = inner.find(',') else { search_from = after_fn; continue; };
                let recv = inner[..comma].trim();
                let rest_args = &inner[comma + 1..];
                let recv_ok = recv.strip_prefix('&').and_then(|r| {
                    let r = r.trim_start();
                    let (g, after_g) = purust_read_ident(r, 0)?;
                    let r2 = r[after_g..].trim_start().strip_prefix('(')?.trim_start().strip_prefix(')')?;
                    if r2.trim().is_empty() && getter_names.contains(g) { Some(()) } else { None }
                }).is_some();
                if !recv_ok || !purust_is_pure_emit_args(rest_args) {
                    search_from = after_fn; continue;
                }
                ranges.push((m_start, end + 1));
                search_from = end + 1;
            }
        }

        // Pattern B: standalone `if let Some(e) = SLOT.get() { purust_emitter_emit(e, <pure args>); }`
        {
            let mut search_from = 0usize;
            while let Some(rel) = code[search_from..].find("if") {
                let m_start = search_from + rel;
                let after_if = m_start + 2;
                if (m_start > 0 && purust_rust_word(cb[m_start - 1]))
                    || !cb.get(after_if).is_some_and(|c| c.is_ascii_whitespace())
                    || !purust_is_stmt_boundary(code, m_start)
                {
                    search_from = after_if; continue;
                }
                let try_b = (|| -> Option<usize> {
                    let r = code[after_if..].trim_start();
                    let r = r.strip_prefix("let")?;
                    if !r.starts_with(char::is_whitespace) { return None; }
                    let r = r.trim_start();
                    let r = r.strip_prefix("std::option::").unwrap_or(r);
                    let r = r.strip_prefix("Option::").unwrap_or(r);
                    let r = r.strip_prefix("Some")?.trim_start().strip_prefix('(')?.trim_start();
                    let (bind_var, after_bv) = purust_read_ident(r, 0)?;
                    let r = r[after_bv..].trim_start().strip_prefix(')')?.trim_start().strip_prefix('=')?.trim_start();
                    let (slot, after_sl) = purust_read_ident(r, 0)?;
                    if !slot_names.contains(slot) { return None; }
                    let r = r[after_sl..].trim_start().strip_prefix('.')?.trim_start().strip_prefix("get")?.trim_start();
                    let r = r.strip_prefix('(')?.trim_start().strip_prefix(')')?.trim_start();
                    if !r.starts_with('{') { return None; }
                    let open_brace = code.len() - r.len();
                    let close_brace = purust_find_matching_delim(code, open_brace, b'{', b'}')?;
                    let after_close = code[close_brace + 1..].trim_start();
                    if after_close.starts_with("else")
                        && !after_close.as_bytes().get(4).is_some_and(|&c| purust_rust_word(c))
                    {
                        return None;
                    }
                    let body = code[open_brace + 1..close_brace].trim();
                    let b1 = body.strip_prefix("Purs_Node_EventEmitter::").unwrap_or(body);
                    let b2 = b1.strip_prefix("purust_emitter_emit")?.trim_start();
                    if !b2.starts_with('(') { return None; }
                    let open_p = body.len() - b2.len();
                    let close_p = purust_find_matching_delim(body, open_p, b'(', b')')?;
                    let trailing = body[close_p + 1..].trim();
                    if trailing != ";" && !trailing.is_empty() { return None; }
                    let inner = &body[open_p + 1..close_p];
                    let comma = inner.find(',')?;
                    let recv = inner[..comma].trim();
                    let rest_args = &inner[comma + 1..];
                    let recv_bare = recv.strip_prefix('&').map(|x| x.trim_start()).unwrap_or(recv);
                    if recv_bare != bind_var { return None; }
                    if !purust_is_pure_emit_args(rest_args) { return None; }
                    Some(close_brace + 1)
                })();
                if let Some(end_pos) = try_b {
                    ranges.push((m_start, end_pos));
                    search_from = end_pos;
                } else {
                    search_from = after_if;
                }
            }
        }

        if ranges.is_empty() { return it; }
        ranges.sort_by_key(|r| r.0);
        let mut next_text = String::with_capacity(it.text.len());
        let mut prev = 0usize;
        for (s, e) in ranges {
            if s < prev { continue; }
            next_text.push_str(&it.text[prev..s]);
            prev = e;
        }
        next_text.push_str(&it.text[prev..]);
        purust_rebuild_ffi_item(it, next_text)
    }).collect()
}

fn purust_is_std_rust_type(nm: &str) -> bool {
    matches!(
        nm,
        "Option" | "Some" | "None" | "Result" | "Ok" | "Err" | "Vec" | "String" | "Box"
        | "Rc" | "Arc" | "Weak" | "Send" | "Sync" | "Copy" | "Clone" | "Sized" | "Drop"
        | "Default" | "Debug" | "Display" | "PartialEq" | "Eq" | "PartialOrd" | "Ord"
        | "Hash" | "Fn" | "FnMut" | "FnOnce" | "Iterator" | "IntoIterator" | "From" | "Into"
        | "TryFrom" | "TryInto" | "AsRef" | "AsMut" | "Deref" | "DerefMut" | "PhantomData"
        | "UnknownType" | "Value" | "PursString" | "RecordFields" | "PerceusPtr"
        | "CellLock" | "Self"
    )
}

fn purust_is_func_n_type(nm: &str) -> bool {
    nm.strip_prefix("Func").is_some_and(|rest| !rest.is_empty() && rest.bytes().all(|c| c.is_ascii_digit()))
}

fn purust_has_let_binding(code: &str, nm: &str) -> bool {
    let b = code.as_bytes();
    for (pos, _) in code.match_indices("let") {
        if pos > 0 && purust_rust_word(b[pos - 1]) { continue; }
        let after = pos + 3;
        if !b.get(after).is_some_and(|c| c.is_ascii_whitespace()) { continue; }
        let mut p = purust_skip_ws(b, after);
        if let Some(("mut", n1)) = purust_read_ident(code, p) {
            if b.get(n1).is_some_and(|c| c.is_ascii_whitespace()) { p = purust_skip_ws(b, n1); }
        }
        if let Some((w, _)) = purust_read_ident(code, p) {
            if w == nm { return true; }
        }
    }
    false
}

fn purust_has_sig_param(sig_code: &str, nm: &str) -> bool {
    let b = sig_code.as_bytes();
    for (pos, _) in sig_code.match_indices(nm) {
        if pos > 0 && purust_rust_word(b[pos - 1]) { continue; }
        let after = pos + nm.len();
        if after < b.len() && purust_rust_word(b[after]) { continue; }
        let p = purust_skip_ws(b, after);
        if b.get(p) == Some(&b':') { return true; }
    }
    false
}

fn purust_item_has_unresolved_wildcard_ref(
    it: &PurustParsedFfiItem,
    by_def: &std::collections::HashMap<String, Vec<usize>>,
) -> bool {
    let code = &it.code;
    let cb = code.as_bytes();
    let sig_stripped = it.sig_text.as_deref().map(purust_strip_comments_and_strings);
    let mut i = 0usize;
    while i < cb.len() {
        if (cb[i].is_ascii_lowercase() || cb[i] == b'_') && (i == 0 || !purust_rust_word(cb[i - 1])) {
            let preceded_by_dot_or_colon = i > 0 && matches!(cb[i - 1], b'.' | b':');
            if let Some((nm, nk)) = purust_read_ident(code, i) {
                let p = purust_skip_ws(cb, nk);
                if !preceded_by_dot_or_colon && cb.get(p) == Some(&b'(') {
                    if it.fn_name.as_deref() != Some(nm)
                        && !by_def.contains_key(nm)
                        && !matches!(nm, "if" | "while" | "for" | "match" | "return" | "drop" | "sizeof" | "alignof")
                        && !purust_has_let_binding(code, nm)
                        && !sig_stripped.as_deref().is_some_and(|sc| purust_has_sig_param(sc, nm))
                    {
                        return true;
                    }
                }
                i = nk;
                continue;
            }
        } else if cb[i].is_ascii_uppercase() && (i == 0 || !purust_rust_word(cb[i - 1])) {
            let preceded_by_colons = i >= 2 && cb[i - 2] == b':' && cb[i - 1] == b':';
            if let Some((nm, nk)) = purust_read_ident(code, i) {
                if !preceded_by_colons
                    && nm.len() > 1
                    && !by_def.contains_key(nm)
                    && !purust_is_std_rust_type(nm)
                    && !nm.starts_with("Purs_")
                    && !purust_is_func_n_type(nm)
                {
                    return true;
                }
                i = nk;
                continue;
            }
        }
        i += 1;
    }
    false
}

fn purust_compute_ffi_closure(
    items: &[PurustParsedFfiItem],
    seed_idxs: &[usize],
) -> std::collections::HashSet<usize> {
    let mut by_def: std::collections::HashMap<String, Vec<usize>> = std::collections::HashMap::new();
    let mut wildcard_use_idxs = Vec::new();
    for (idx, it) in items.iter().enumerate() {
        if it.kind == PurustFfiKind::Use && it.is_wildcard_use { wildcard_use_idxs.push(idx); }
        for d in &it.defined_names { by_def.entry(d.clone()).or_default().push(idx); }
    }
    let mut kept: std::collections::HashSet<usize> = seed_idxs.iter().copied().collect();
    let mut queue: Vec<usize> = seed_idxs.to_vec();
    while let Some(idx) = queue.pop() {
        let it = &items[idx];
        for r in &it.refs {
            if let Some(defs) = by_def.get(r) {
                for &d_idx in defs {
                    if kept.insert(d_idx) { queue.push(d_idx); }
                }
            }
        }
        if !wildcard_use_idxs.is_empty()
            && it.kind != PurustFfiKind::Use
            && it.kind != PurustFfiKind::InnerAttr
            && purust_item_has_unresolved_wildcard_ref(it, &by_def)
        {
            for &w_idx in &wildcard_use_idxs {
                if kept.insert(w_idx) { queue.push(w_idx); }
            }
        }
        if matches!(it.kind, PurustFfiKind::Struct | PurustFfiKind::Enum | PurustFfiKind::Type | PurustFfiKind::Trait) {
            for (j, cand) in items.iter().enumerate() {
                if cand.kind == PurustFfiKind::Impl
                    && cand.impl_idents.iter().any(|nm| it.defined_names.contains(nm))
                    && kept.insert(j)
                {
                    queue.push(j);
                }
            }
        }
    }
    kept
}

pub fn Purust_Threading_analyzeFfiSummary(mod_prefix: String, ffi_content: String) -> Value {
    if ffi_content.trim().is_empty() {
        return Value::record_raw([
            ("canSplit", Value::Bool(true)),
            ("exports", mk_array(Vec::new())),
            ("wholeCrates", mk_array(Vec::new())),
            ("wholeThreaded", Value::Bool(false)),
        ]);
    }
    let whole_code = purust_strip_comments_and_strings(&ffi_content);
    let whole_threaded = purust_code_has_threaded_marker(&whole_code) || purust_code_has_non_sync_static(&whole_code);
    let mut whole_crates_set = std::collections::HashSet::new();
    let mut whole_crates_vec = Vec::new();
    let wb = whole_code.as_bytes();
    for (pos, _) in whole_code.match_indices("Purs_") {
        if pos > 0 && purust_rust_word(wb[pos - 1]) { continue; }
        if let Some((mk, after_mk)) = purust_read_ident(&whole_code, pos + 5) {
            if wb.get(after_mk..after_mk + 2) == Some(b"::") && whole_crates_set.insert(mk.to_owned()) {
                whole_crates_vec.push(Value::String(mk.to_owned()));
            }
        }
    }

    let Some(base_items) = purust_parse_ffi_items(&ffi_content) else {
        return Value::record_raw([
            ("canSplit", Value::Bool(false)),
            ("exports", mk_array(Vec::new())),
            ("wholeCrates", mk_array(whole_crates_vec)),
            ("wholeThreaded", Value::Bool(whole_threaded)),
        ]);
    };

    let items = purust_elide_dead_singleton_emitter_emits(base_items);
    let mut exports_list = Vec::new();
    for (idx, it) in items.iter().enumerate() {
        if it.kind != PurustFfiKind::Fn || !it.is_pub { continue; }
        let Some(ref fn_name) = it.fn_name else { continue; };
        let closure = purust_compute_ffi_closure(&items, &[idx]);
        let mut threaded = false;
        let mut crates_set = std::collections::HashSet::new();
        let mut crates_vec = Vec::new();
        let mut helper_refs = Vec::new();
        for &j in &closure {
            let cur = &items[j];
            if cur.requires_threaded || cur.non_sync_static { threaded = true; }
            for (mk, sym) in &cur.purs_refs {
                if crates_set.insert(mk.clone()) { crates_vec.push(Value::String(mk.clone())); }
                if !sym.is_empty() {
                    helper_refs.push(Value::record_raw([
                        ("modKey", Value::String(mk.clone())),
                        ("sym", Value::String(sym.clone())),
                    ]));
                }
            }
        }
        let short_name = fn_name.strip_prefix(&mod_prefix).unwrap_or(fn_name).to_owned();
        exports_list.push(Value::record_raw([
            ("crates", mk_array(crates_vec)),
            ("fullName", Value::String(fn_name.clone())),
            ("helperRefs", mk_array(helper_refs)),
            ("name", Value::String(short_name)),
            ("threaded", Value::Bool(threaded)),
        ]));
    }
    Value::record_raw([
        ("canSplit", Value::Bool(true)),
        ("exports", mk_array(exports_list)),
        ("wholeCrates", mk_array(whole_crates_vec)),
        ("wholeThreaded", Value::Bool(whole_threaded)),
    ])
}

pub fn Purust_Threading_pruneFfiForSingleThreadedKeeping(
    mod_prefix: String,
    ffi_content: String,
    threaded_mod_keys_val: Value,
    keep_exports_val: Value,
) -> Value {
    let mk_unpruned = |code: String| Value::record_raw([
        ("code", Value::String(code)),
        ("omittedExports", mk_array(Vec::new())),
        ("pruned", Value::Bool(false)),
    ]);
    if ffi_content.trim().is_empty() { return mk_unpruned(ffi_content); }
    let Some(base_items) = purust_parse_ffi_items(&ffi_content) else { return mk_unpruned(ffi_content); };

    let threaded_key_set: std::collections::HashSet<String> = threaded_mod_keys_val
        .unwrap_array()
        .iter()
        .map(|v| v.unwrap_string_ref().to_owned())
        .collect();
    let keep_set: std::collections::HashSet<String> = keep_exports_val
        .unwrap_array()
        .iter()
        .map(|v| v.unwrap_string_ref().to_owned())
        .collect();
    let item_touches_threaded = |it: &PurustParsedFfiItem| {
        it.purs_refs.iter().any(|(mk, _)| threaded_key_set.contains(mk))
    };
    let is_protected_export = |it: &PurustParsedFfiItem| {
        if it.kind != PurustFfiKind::Fn || !it.is_pub || keep_set.is_empty() {
            return false;
        }
        let Some(ref fn_name) = it.fn_name else { return false; };
        let short_name = fn_name.strip_prefix(&mod_prefix).unwrap_or(fn_name);
        keep_set.contains(short_name) || keep_set.contains(fn_name.as_str())
    };
    let needs_pruning = base_items.iter().any(|it| {
        it.requires_threaded || it.non_sync_static || item_touches_threaded(it)
    });
    if !needs_pruning { return mk_unpruned(ffi_content); }

    let mut protected_touches_non_sync = false;
    if !keep_set.is_empty() {
        for (idx, it) in base_items.iter().enumerate() {
            if !is_protected_export(it) { continue; }
            let cl = purust_compute_ffi_closure(&base_items, &[idx]);
            if cl.iter().any(|&j| base_items[j].non_sync_static) {
                protected_touches_non_sync = true;
                break;
            }
        }
    }
    let items = if protected_touches_non_sync {
        base_items
    } else {
        purust_elide_dead_singleton_emitter_emits(base_items)
    };
    let mut seeds = Vec::new();
    for (idx, it) in items.iter().enumerate() {
        if it.kind == PurustFfiKind::InnerAttr || is_protected_export(it) {
            seeds.push(idx);
        } else if (it.kind == PurustFfiKind::Fn && it.is_pub && it.fn_name.is_some() && !it.is_async)
            || (matches!(it.kind, PurustFfiKind::Type | PurustFfiKind::Struct | PurustFfiKind::Enum | PurustFfiKind::Trait) && it.is_pub)
        {
            let cl = purust_compute_ffi_closure(&items, &[idx]);
            if cl.iter().all(|&j| {
                let cur = &items[j];
                !cur.requires_threaded && !cur.non_sync_static && !item_touches_threaded(cur)
            }) {
                seeds.push(idx);
            }
        }
    }

    let mut kept = purust_compute_ffi_closure(&items, &seeds);
    if kept.len() == items.len() {
        return mk_unpruned(ffi_content);
    }

    let mut local_def_idxs: std::collections::HashMap<String, Vec<usize>> = std::collections::HashMap::new();
    for (idx, it) in items.iter().enumerate() {
        if it.kind == PurustFfiKind::Use { continue; }
        for d in &it.defined_names { local_def_idxs.entry(d.clone()).or_default().push(idx); }
    }
    let use_leading_seg = |code: &str| -> Option<String> {
        let mut s = code.trim_start();
        if let Some(rest) = s.strip_prefix("pub") {
            let r = rest.trim_start();
            if let Some(after_paren) = r.strip_prefix('(') {
                if let Some(close) = after_paren.find(')') {
                    s = after_paren[close + 1..].trim_start();
                }
            } else if rest.as_bytes().first().is_some_and(|b| b.is_ascii_whitespace()) {
                s = r;
            }
        }
        let after_use = s.strip_prefix("use")?;
        if !after_use.as_bytes().first().is_some_and(|b| b.is_ascii_whitespace()) {
            return None;
        }
        let path = after_use.trim_start();
        let (ident, end) = purust_read_ident(path, 0)?;
        if path[end..].trim_start().starts_with("::") {
            Some(ident.to_owned())
        } else {
            None
        }
    };
    let use_imports_threaded_crate = |code: &str| -> bool {
        let mut s = code.trim_start();
        if let Some(rest) = s.strip_prefix("pub") {
            let r = rest.trim_start();
            if let Some(after_paren) = r.strip_prefix('(') {
                if let Some(close) = after_paren.find(')') {
                    s = after_paren[close + 1..].trim_start();
                }
            } else if rest.as_bytes().first().is_some_and(|b| b.is_ascii_whitespace()) {
                s = r;
            }
        }
        if let Some(after_use) = s.strip_prefix("use") {
            if after_use.as_bytes().first().is_some_and(|b| b.is_ascii_whitespace()) {
                if let Some((ident, _)) = purust_read_ident(after_use.trim_start(), 0) {
                    if ident == "tokio" || ident == "rayon" {
                        return true;
                    }
                }
            }
        }
        false
    };
    let mut retainable_use_idxs = std::collections::HashSet::new();
    for (idx, it) in items.iter().enumerate() {
        if it.kind != PurustFfiKind::Use { continue; }
        if kept.contains(&idx) { retainable_use_idxs.insert(idx); continue; }
        if it.requires_threaded || item_touches_threaded(it) || use_imports_threaded_crate(&it.code) { continue; }
        let has_local_path = purust_has_word(&it.code, "self") && it.code.contains("self::")
            || purust_has_word(&it.code, "crate") && it.code.contains("crate::");
        let mut refs_pruned_local = false;
        if has_local_path {
            for r in &it.refs {
                if let Some(defs) = local_def_idxs.get(r) {
                    if defs.iter().any(|d_idx| !kept.contains(d_idx)) {
                        refs_pruned_local = true;
                        break;
                    }
                }
            }
        }
        if !refs_pruned_local {
            if let Some(lead) = use_leading_seg(&it.code) {
                if let Some(defs) = local_def_idxs.get(&lead) {
                    if defs.iter().any(|d_idx| !kept.contains(d_idx)) {
                        refs_pruned_local = true;
                    }
                }
            }
        }
        if !refs_pruned_local { retainable_use_idxs.insert(idx); }
    }

    let is_sig_relevant = |it: &PurustParsedFfiItem| {
        matches!(
            it.kind,
            PurustFfiKind::Use | PurustFfiKind::Type | PurustFfiKind::Struct | PurustFfiKind::Enum | PurustFfiKind::Trait | PurustFfiKind::Const
        ) || (it.kind == PurustFfiKind::Fn && purust_has_word(&it.header_code, "const"))
    };

    let mut avail_sig_defs = std::collections::HashSet::new();
    for &idx in &kept {
        if is_sig_relevant(&items[idx]) {
            for d in &items[idx].defined_names { avail_sig_defs.insert(d.clone()); }
        }
    }
    for &idx in &retainable_use_idxs {
        for d in &items[idx].defined_names { avail_sig_defs.insert(d.clone()); }
    }

    let mut pruned_sig_defs = std::collections::HashSet::new();
    let mut has_pruned_wildcard_use = false;
    for (idx, it) in items.iter().enumerate() {
        if kept.contains(&idx) || retainable_use_idxs.contains(&idx) { continue; }
        if it.kind == PurustFfiKind::Use && it.is_wildcard_use { has_pruned_wildcard_use = true; }
        if is_sig_relevant(it) {
            for d in &it.defined_names {
                if !avail_sig_defs.contains(d) { pruned_sig_defs.insert(d.clone()); }
            }
        }
    }

    let is_std_sig_type = |id: &str| matches!(
        id,
        "Option" | "Result" | "Vec" | "String" | "Box" | "Rc" | "Arc" | "Weak"
        | "Send" | "Sync" | "Copy" | "Clone" | "Sized" | "Fn" | "FnMut" | "FnOnce"
        | "UnknownType" | "Value" | "PursString" | "RecordFields" | "PerceusPtr"
        | "CellLock" | "Self"
    );

    let mut stubbed_idxs = std::collections::HashSet::new();
    let mut omitted_exports = Vec::new();
    for (idx, it) in items.iter().enumerate() {
        if kept.contains(&idx) { continue; }
        if it.kind == PurustFfiKind::Fn && it.is_pub {
            let Some(ref fn_name) = it.fn_name else { continue; };
            let short_name = fn_name.strip_prefix(&mod_prefix).unwrap_or(fn_name).to_owned();
            let mut can_stub = !it.is_async && it.sig_text.is_some();
            if can_stub {
                let sig_code = purust_strip_comments_and_strings(it.sig_text.as_deref().unwrap());
                for (mk, _) in purust_collect_purs_refs(&sig_code) {
                    if threaded_key_set.contains(&mk) { can_stub = false; }
                }
                let sig_ids = purust_collect_idents(&sig_code, &[]);
                if can_stub && !pruned_sig_defs.is_empty() {
                    for id in &sig_ids {
                        if id != fn_name && pruned_sig_defs.contains(id) {
                            can_stub = false;
                            break;
                        }
                    }
                }
                if can_stub && has_pruned_wildcard_use {
                    for id in &sig_ids {
                        if id.as_bytes().first().is_some_and(|c| c.is_ascii_uppercase())
                            && !avail_sig_defs.contains(id)
                            && !is_std_sig_type(id)
                            && !id.starts_with("Purs_")
                            && !purust_is_func_n_type(id)
                        {
                            can_stub = false;
                            break;
                        }
                    }
                }
                if can_stub {
                    stubbed_idxs.insert(idx);
                }
            }
            if !can_stub {
                omitted_exports.push(Value::String(short_name));
                omitted_exports.push(Value::String(fn_name.clone()));
            }
        }
    }
    if !kept.is_empty() || !stubbed_idxs.is_empty() {
        for &idx in &retainable_use_idxs {
            kept.insert(idx);
        }
    }

    let mut out_parts = Vec::new();
    for (idx, it) in items.iter().enumerate() {
        if kept.contains(&idx) {
            out_parts.push(it.text.clone());
        } else if stubbed_idxs.contains(&idx) {
            out_parts.push(format!("{} {{ unimplemented!() }}", it.sig_text.as_deref().unwrap().trim_end()));
        }
    }
    let mut joined = out_parts.join("\n\n");
    joined.push('\n');
    Value::record_raw([
        ("code", Value::String(joined)),
        ("omittedExports", mk_array(omitted_exports)),
        ("pruned", Value::Bool(true)),
    ])
}
