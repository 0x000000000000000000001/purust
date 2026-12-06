// Generated/adapted from src/Purust/Utf16.js.
package Purust_Utf16

import (
	"fmt"
	"strings"
	"unicode/utf16"
	"unicode/utf8"
)

func utf16Scalar(unit uint16) uint32 {
	if unit < 0xd800 {
		return uint32(unit)
	}
	return uint32(unit) + 0x800
}

func utf16EscapeScalar(code uint32) string {
	switch code {
	case 0x22:
		return `\"`
	case 0x27:
		return `\'`
	case 0x5c:
		return `\\`
	default:
		if code >= 0x20 && code <= 0x7e {
			return string(rune(code))
		}
		return fmt.Sprintf(`\u{%x}`, code)
	}
}

// Decode one UTF-16 code unit from a Go string. PureScript strings may carry
// isolated surrogates encoded in WTF-8 (`0xed 0xa0..0xbf 0x80..0xbf`), which
// `utf8.DecodeRuneInString` would otherwise replace with U+FFFD.
func purustDecodeUnitRune(s string) (rune, int) {
	if len(s) >= 3 && s[0] == 0xed && s[1] >= 0xa0 && s[1] <= 0xbf && s[2]&0xc0 == 0x80 {
		return rune(s[0]&0x0f)<<12 | rune(s[1]&0x3f)<<6 | rune(s[2]&0x3f), 3
	}
	return utf8.DecodeRuneInString(s)
}

func RustStrLiteral(value string) string {
	var b strings.Builder
	b.WriteByte('"')
	for i := 0; i < len(value); {
		r, size := purustDecodeUnitRune(value[i:])
		i += size
		if r > 0xFFFF {
			r1, r2 := utf16.EncodeRune(r)
			b.WriteString(utf16EscapeScalar(utf16Scalar(uint16(r1))))
			b.WriteString(utf16EscapeScalar(utf16Scalar(uint16(r2))))
		} else {
			b.WriteString(utf16EscapeScalar(utf16Scalar(uint16(r))))
		}
	}
	b.WriteByte('"')
	return b.String()
}

func RustStringLiteral(value string) string {
	return "String::from(" + RustStrLiteral(value) + ")"
}

func RustCharLiteral(value string) string {
	r, _ := purustDecodeUnitRune(value)
	var unit uint16
	if r > 0xFFFF {
		r1, _ := utf16.EncodeRune(r)
		unit = uint16(r1)
	} else {
		unit = uint16(r)
	}
	return "'" + utf16EscapeScalar(utf16Scalar(unit)) + "'"
}

var RuntimeHelpers = "\n// Internal strings store one Rust scalar per UTF-16 code unit, in code-unit\n// order. Scalars >= D800 are shifted past Rust's surrogate hole.\n#[inline]\npub fn purust_char_from_code_unit(unit: u16) -> char {\n    let value = unit as u32;\n    char::from_u32(if value < 0xd800 { value } else { value + 0x800 }).unwrap()\n}\n\n#[inline]\npub fn purust_char_to_code_unit(value: char) -> u16 {\n    let value = value as u32;\n    assert!(value <= 0x107ff, \"Expected an encoded UTF-16 code unit\");\n    (if value < 0xd800 { value } else { value - 0x800 }) as u16\n}\n\npub fn purust_string_from_utf16(units: &[u16]) -> String {\n    units.iter().copied().map(purust_char_from_code_unit).collect()\n}\n\npub fn purust_string_to_utf16(value: &str) -> Vec<u16> {\n    value.chars().map(purust_char_to_code_unit).collect()\n}\n\npub fn purust_string_from_utf8(value: &str) -> String {\n    if value.is_ascii() { return value.to_owned(); }\n    value.encode_utf16().map(purust_char_from_code_unit).collect()\n}\n\npub fn purust_string_to_utf8_lossy(value: &str) -> std::string::String {\n    if value.is_ascii() { return value.to_owned(); }\n    std::string::String::from_utf16_lossy(&purust_string_to_utf16(value))\n}\n"
