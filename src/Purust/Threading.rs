// Visit only code spans. Literals and comments are left byte-exact, including
// nested comments, raw strings, Unicode characters and Rust lifetimes.
fn purust_rust_word(byte: u8) -> bool {
    byte.is_ascii_alphanumeric() || byte == b'_'
}

fn purust_visit_rust_code(source: &str, mut visit: impl FnMut(usize, usize)) {
    static CHARACTER: std::sync::OnceLock<fancy_regex::Regex> = std::sync::OnceLock::new();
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
                let character = CHARACTER.get_or_init(|| fancy_regex::Regex::new(
                    r"^'(?:\\(?:u\{[0-9a-fA-F_]+\}|x[0-9a-fA-F]{2}|[^\r\n])|[^'\\\r\n])'"
                ).unwrap());
                protected = character.find(rest).unwrap().map(|m| i + m.end());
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

fn purust_thread_ownership(code: &str, result: &mut String) {
    let replaced;
    let code = if code.contains("std::rc::Rc") {
        replaced = code.replace("use std::rc::Rc;", "use std::sync::Arc as Rc;")
            .replace("std::rc::Rc", "std::sync::Arc");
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

pub fn Purust_Threading_threadedRust(source: String) -> String {
    purust_map_rust_code(&source, purust_thread_ownership)
}

pub fn Purust_Threading_threadedPrelude(source: String) -> String {
    purust_map_rust_code(&source, |code, result| {
        let mut owned = String::with_capacity(code.len());
        purust_thread_ownership(code, &mut owned);
        result.push_str(&owned.replace(") -> R>),", ") -> R + Send + Sync>),")
            .replace("dyn std::any::Any>", "dyn std::any::Any + Send + Sync>"));
    })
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
        if b.is_ascii_uppercase() {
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
                    if j > i + 7 { structs.insert(src[i..j].to_owned()); }
                    i = j; continue;
                } else if b == b'T' && src[i..].starts_with("TypedRecord_") {
                    let mut j = i + 12;
                    while j < n && purust_rust_word(bytes[j]) { j += 1; }
                    if j > i + 12 { structs.insert(src[i..j].to_owned()); }
                    i = j; continue;
                } else if b == b'C' && src[i..].starts_with("ClosedRecord_a") && (i + 14 == n || !purust_rust_word(bytes[i + 14])) {
                    structs.insert("ClosedRecord_a".to_owned());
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
    mk_array(out)
}
