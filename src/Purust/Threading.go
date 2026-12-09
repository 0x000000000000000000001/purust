package Purust_Threading

import (
	"regexp"
	"strings"
)

var (
	reRawStart   = regexp.MustCompile(`^(?:br|cr|r)(#*)"`)
	reCharLit    = regexp.MustCompile(`^'(?:\\(?:u\{[0-9a-fA-F_]+\}|x[0-9a-fA-F]{2}|[^\r\n])|[^'\\\r\n])'`)
	rePursModule = regexp.MustCompile(`\bPurs_([A-Za-z_][A-Za-z0-9_]*)::`)
)

func isWordByte(b byte) bool {
	return (b >= 'a' && b <= 'z') || (b >= 'A' && b <= 'Z') || (b >= '0' && b <= '9') || b == '_'
}

func mapCode(source string, transform func(string) string) string {
	var result strings.Builder
	result.Grow(len(source))
	start := 0
	i := 0
	n := len(source)
	protect := func(end int) {
		result.WriteString(transform(source[start:i]))
		result.WriteString(source[i:end])
		i = end
		start = end
	}
	for i < n {
		if strings.HasPrefix(source[i:], "//") {
			rel := strings.IndexByte(source[i+2:], '\n')
			if rel < 0 {
				protect(n)
			} else {
				protect(i + 2 + rel)
			}
		} else if strings.HasPrefix(source[i:], "/*") {
			end := i + 2
			depth := 1
			for end < n && depth > 0 {
				if strings.HasPrefix(source[end:], "/*") {
					depth++
					end += 2
				} else if strings.HasPrefix(source[end:], "*/") {
					depth--
					end += 2
				} else {
					end++
				}
			}
			protect(end)
		} else {
			if (i == 0 || !isWordByte(source[i-1])) && (source[i] == 'r' || source[i] == 'b' || source[i] == 'c') {
				if m := reRawStart.FindStringSubmatch(source[i:]); m != nil {
					closeTok := `"` + m[1]
					searchFrom := i + len(m[0])
					rel := strings.Index(source[searchFrom:], closeTok)
					if rel < 0 {
						protect(n)
					} else {
						protect(searchFrom + rel + len(closeTok))
					}
					continue
				}
			}
			if source[i] == '"' {
				end := i + 1
				for end < n {
					if source[end] == '\\' {
						end += 2
					} else {
						c := source[end]
						end++
						if c == '"' {
							break
						}
					}
				}
				if end > n {
					end = n
				}
				protect(end)
			} else if source[i] == '\'' {
				if loc := reCharLit.FindStringIndex(source[i:]); loc != nil {
					protect(i + loc[1])
				} else {
					i++
				}
			} else {
				i++
			}
		}
	}
	result.WriteString(transform(source[start:]))
	return result.String()
}

func replaceStaticBounds(code string) string {
	const needle = " + 'static"
	if !strings.Contains(code, needle) {
		return code
	}
	var b strings.Builder
	b.Grow(len(code) + 32)
	pos := 0
	for {
		idx := strings.Index(code[pos:], needle)
		if idx < 0 {
			b.WriteString(code[pos:])
			break
		}
		abs := pos + idx
		b.WriteString(code[pos:abs])
		hasSyncOrSend := abs >= 4 && (code[abs-4:abs] == "Sync" || code[abs-4:abs] == "Send") && (abs == 4 || !isWordByte(code[abs-5]))
		if hasSyncOrSend {
			b.WriteString(needle)
		} else {
			b.WriteString(" + Send + Sync + 'static")
		}
		pos = abs + len(needle)
	}
	return b.String()
}

func ownership(code string) string {
	s := strings.ReplaceAll(code, "use std::rc::Rc;", "use std::sync::Arc as Rc;")
	s = strings.ReplaceAll(s, "std::rc::Rc", "std::sync::Arc")
	return replaceStaticBounds(s)
}

func ThreadedRust(source string) string {
	return mapCode(source, ownership)
}

func ThreadedPrelude(source string) string {
	return mapCode(source, func(code string) string {
		s := ownership(code)
		s = strings.ReplaceAll(s, ") -> R>),", ") -> R + Send + Sync>),")
		s = strings.ReplaceAll(s, "dyn std::any::Any>", "dyn std::any::Any + Send + Sync>")
		return s
	})
}

func RustModules(source string) []string {
	seen := map[string]bool{}
	out := make([]string, 0)
	mapCode(source, func(code string) string {
		for _, m := range rePursModule.FindAllStringSubmatch(code, -1) {
			if !seen[m[1]] {
				seen[m[1]] = true
				out = append(out, m[1])
			}
		}
		return ""
	})
	return out
}
