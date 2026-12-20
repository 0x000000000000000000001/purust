// JS strings expose the exact UTF-16 code units preserved by tcorefn.
const scalar = unit => unit < 0xd800 ? unit : unit + 0x800;
const escape = code => {
  if (code === 0x22) return '\\"';
  if (code === 0x27) return "\\'";
  if (code === 0x5c) return '\\\\';
  if (code >= 0x20 && code <= 0x7e) return String.fromCharCode(code);
  return `\\u{${code.toString(16)}}`;
};

export const rustStrLiteral = value => {
  let literal = '';
  for (let i = 0; i < value.length; i++) literal += escape(scalar(value.charCodeAt(i)));
  return `"${literal}"`;
};

export const rustStringLiteral = value => `String::from(${rustStrLiteral(value)})`;

export const rustCharLiteral = value => `'${escape(scalar(value.charCodeAt(0)))}'`;

export const runtimeHelpers = String.raw`
// Internal strings store one Rust scalar per UTF-16 code unit, in code-unit
// order. Scalars >= D800 are shifted past Rust's surrogate hole.
#[inline]
pub fn purust_char_from_code_unit(unit: u16) -> char {
    let value = unit as u32;
    char::from_u32(if value < 0xd800 { value } else { value + 0x800 }).unwrap()
}

#[inline]
pub fn purust_char_to_code_unit(value: char) -> u16 {
    let value = value as u32;
    assert!(value <= 0x107ff, "Expected an encoded UTF-16 code unit");
    (if value < 0xd800 { value } else { value - 0x800 }) as u16
}

pub fn purust_string_from_utf16(units: &[u16]) -> String {
    let mut out = Vec::with_capacity(units.len());
    let mut i = 0;
    while i < units.len() {
        let u = units[i];
        if u < 0x80 {
            out.push(u as u8);
            i += 1;
        } else {
            let mut s = unsafe { String::from_utf8_unchecked(out) };
            for &u in &units[i..] {
                s.push(purust_char_from_code_unit(u));
            }
            return s;
        }
    }
    unsafe { String::from_utf8_unchecked(out) }
}

pub fn purust_string_to_utf16(value: &str) -> Vec<u16> {
    let bytes = value.as_bytes();
    let mut out = Vec::with_capacity(bytes.len());
    if value.is_ascii() {
        out.extend(bytes.iter().map(|&b| b as u16));
        return out;
    }
    let mut i = 0;
    while i < bytes.len() {
        let b = bytes[i];
        if b < 0x80 {
            out.push(b as u16);
            i += 1;
        } else {
            let ch = unsafe { value.get_unchecked(i..) }.chars().next().unwrap();
            out.push(purust_char_to_code_unit(ch));
            i += ch.len_utf8();
        }
    }
    out
}

pub fn purust_string_from_utf8(value: &str) -> String {
    if value.is_ascii() || value.chars().all(|c| (c as u32) < 0xd800) {
        return value.to_owned();
    }
    value.encode_utf16().map(purust_char_from_code_unit).collect()
}

#[inline]
pub fn purust_string_to_utf8_cow(value: &str) -> std::borrow::Cow<'_, str> {
    if value.is_ascii() || value.chars().all(|c| (c as u32) < 0xd800) {
        return std::borrow::Cow::Borrowed(value);
    }
    std::borrow::Cow::Owned(std::string::String::from_utf16_lossy(&purust_string_to_utf16(value)))
}

pub fn purust_string_to_utf8_lossy(value: &str) -> std::string::String {
    purust_string_to_utf8_cow(value).into_owned()
}

/// Lossless internal PureScript UTF-16-encoded string for FFI functions that
/// explicitly opt out of UTF-8 conversion (e.g. exact JS surrogate semantics).
#[derive(Clone, Debug, Default, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct RawString(pub String);

impl RawString {
    #[inline]
    pub fn new(raw: String) -> Self { Self(raw) }
    #[inline]
    pub fn from_utf8(value: &str) -> Self { Self(purust_string_from_utf8(value)) }
    #[inline]
    pub fn from_utf16(units: &[u16]) -> Self { Self(purust_string_from_utf16(units)) }
    #[inline]
    pub fn as_str(&self) -> &str { self.0.as_str() }
    #[inline]
    pub fn into_inner(self) -> String { self.0 }
    #[inline]
    pub fn to_utf16(&self) -> Vec<u16> { purust_string_to_utf16(&self.0) }
    #[inline]
    pub fn to_utf8_lossy(&self) -> std::borrow::Cow<'_, str> { purust_string_to_utf8_cow(&self.0) }
}

impl std::ops::Deref for RawString {
    type Target = str;
    #[inline]
    fn deref(&self) -> &str { self.0.as_str() }
}

impl AsRef<str> for RawString {
    #[inline]
    fn as_ref(&self) -> &str { self.0.as_str() }
}

impl From<String> for RawString {
    #[inline]
    fn from(raw: String) -> Self { Self(raw) }
}

impl From<RawString> for String {
    #[inline]
    fn from(raw: RawString) -> Self { raw.0 }
}
`;
