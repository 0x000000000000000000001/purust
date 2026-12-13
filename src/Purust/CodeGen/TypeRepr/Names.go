package Purust_CodeGen_TypeRepr_Names

import (
	"gopurs/output/gopurs_runtime"
	"strconv"
	"strings"
	"unicode/utf16"
)

func sanitizeIdentNamesGo(s string) string {
	firstEscape := -1
	for i := 0; i < len(s); i++ {
		b := s[i]
		if !((b >= 'a' && b <= 'z') || (b >= 'A' && b <= 'Z') || (b >= '0' && b <= '9') || b == '_') {
			firstEscape = i
			break
		}
	}
	if firstEscape < 0 {
		switch s {
		case "type", "fn", "break", "mod", "as", "gen", "use", "pub", "ref", "mut", "move", "let", "if", "loop":
			return s + "_kw"
		default:
			return s
		}
	}
	var sb strings.Builder
	sb.Grow(len(s) + 16)
	sb.WriteString(s[:firstEscape])
	for _, r := range s[firstEscape:] {
		if (r >= 'a' && r <= 'z') || (r >= 'A' && r <= 'Z') || (r >= '0' && r <= '9') || r == '_' {
			sb.WriteByte(byte(r))
		} else {
			switch r {
			case '\'':
				sb.WriteString("_prime")
			case '$':
				sb.WriteString("_dollar_")
			case '-':
				sb.WriteString("_minus_")
			case '.':
				sb.WriteString("_dot_")
			case '"':
				sb.WriteString("_quote_")
			default:
				if r <= 0xFFFF {
					sb.WriteString("_u")
					sb.WriteString(strconv.Itoa(int(r)))
					sb.WriteByte('_')
				} else {
					r1, r2 := utf16.EncodeRune(r)
					sb.WriteString("_u")
					sb.WriteString(strconv.Itoa(int(r1)))
					sb.WriteString("__u")
					sb.WriteString(strconv.Itoa(int(r2)))
					sb.WriteByte('_')
				}
			}
		}
	}
	res := sb.String()
	switch res {
	case "type", "fn", "break", "mod", "as", "gen", "use", "pub", "ref", "mut", "move", "let", "if", "loop":
		return res + "_kw"
	default:
		return res
	}
}

func SanitizeIdentFastImpl(_ gopurs_runtime.Value, value gopurs_runtime.Value) gopurs_runtime.Value {
	return gopurs_runtime.Str(sanitizeIdentNamesGo(value.StrVal()))
}
