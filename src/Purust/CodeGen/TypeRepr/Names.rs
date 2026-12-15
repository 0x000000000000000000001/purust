fn suffix_keyword(s: &str) -> Option<&'static str> {
    match s {
        "type" => Some("type_kw"),
        "fn" => Some("fn_kw"),
        "break" => Some("break_kw"),
        "mod" => Some("mod_kw"),
        "as" => Some("as_kw"),
        "gen" => Some("gen_kw"),
        "use" => Some("use_kw"),
        "pub" => Some("pub_kw"),
        "ref" => Some("ref_kw"),
        "mut" => Some("mut_kw"),
        "move" => Some("move_kw"),
        "let" => Some("let_kw"),
        "if" => Some("if_kw"),
        "loop" => Some("loop_kw"),
        _ => None,
    }
}

pub fn sanitizeIdentFastImpl(_fallback: impl Fn(&str) -> String, value: &str) -> String {
    let bytes = value.as_bytes();
    let mut first_escape: Option<usize> = None;
    for (i, &b) in bytes.iter().enumerate() {
        if !(b.is_ascii_alphanumeric() || b == b'_') {
            first_escape = Some(i);
            break;
        }
    }
    let Some(first) = first_escape else {
        return match suffix_keyword(value) {
            Some(kw) => kw.to_owned(),
            None => value.to_owned(),
        };
    };
    let mut out = String::with_capacity(value.len() + 16);
    out.push_str(&value[..first]);
    for ch in value[first..].chars() {
        if ch.is_ascii_alphanumeric() || ch == '_' {
            out.push(ch);
        } else {
            match ch {
                '\'' => out.push_str("_prime"),
                '$' => out.push_str("_dollar_"),
                '-' => out.push_str("_minus_"),
                '.' => out.push_str("_dot_"),
                '"' => out.push_str("_quote_"),
                _ => {
                    let mut buf = [0u16; 2];
                    for &cu in ch.encode_utf16(&mut buf).iter() {
                        out.push_str("_u");
                        let _ = std::fmt::Write::write_fmt(&mut out, format_args!("{cu}"));
                        out.push('_');
                    }
                }
            }
        }
    }
    if let Some(kw) = suffix_keyword(&out) {
        kw.to_owned()
    } else {
        out
    }
}
