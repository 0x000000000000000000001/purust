package Purust_Threading

import (
	"regexp"
	"sort"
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

func DirectRustDeps(allowed []string, source string) []string {
	if len(allowed) == 0 || len(source) == 0 {
		return nil
	}
	allowedSet := make(map[string]struct{}, len(allowed))
	for _, a := range allowed {
		allowedSet[a] = struct{}{}
	}
	found := make(map[string]struct{}, 16)
	n := len(source)
	i := 0
	for i < n {
		// Skip `use Purs_...::*;` import lines so they don't self-preserve unused imports.
		if (i == 0 || source[i-1] == '\n') && strings.HasPrefix(source[i:], "use Purs_") {
			nl := strings.IndexByte(source[i:], '\n')
			if nl < 0 {
				break
			}
			i += nl + 1
			continue
		}
		b := source[i]
		if b >= 'A' && b <= 'Z' {
			start := i
			i++
			for i < n && isWordByte(source[i]) {
				i++
			}
			tok := source[start:i]
			if strings.HasPrefix(tok, "Purs_") && i+1 < n && source[i] == ':' && source[i+1] == ':' {
				mod := tok[5:]
				if _, ok := allowedSet[mod]; ok {
					found[mod] = struct{}{}
				}
			} else if !strings.HasPrefix(tok, "Purs_") {
				for idx := strings.LastIndexByte(tok, '_'); idx > 0; idx = strings.LastIndexByte(tok[:idx], '_') {
					pref := tok[:idx]
					if _, ok := allowedSet[pref]; ok {
						found[pref] = struct{}{}
						break
					}
				}
			}
		} else {
			i++
		}
	}
	out := make([]string, 0, len(found))
	for k := range found {
		out = append(out, k)
	}
	sort.Strings(out)
	return out
}

func ScanPurustCoreUsageRaw(sources []string) []string {
	structs := make(map[string]struct{}, 128)
	gets := make(map[string]struct{}, 128)
	borrows := make(map[string]struct{}, 64)
	sets := make(map[string]struct{}, 64)
	mats := make(map[string]struct{}, 32)
	for _, src := range sources {
		n := len(src)
		i := 0
		for i < n {
			b := src[i]
			if b == '.' {
				rem := src[i+1:]
				if strings.HasPrefix(rem, "get_") {
					j := i + 5
					for j < n && isWordByte(src[j]) {
						j++
					}
					if j > i+5 && j < n && src[j] == '(' {
						gets[src[i+5:j]] = struct{}{}
					}
					i = j
					continue
				} else if strings.HasPrefix(rem, "set_") {
					j := i + 5
					for j < n && isWordByte(src[j]) {
						j++
					}
					if j > i+5 && j < n && src[j] == '(' {
						sets[src[i+5:j]] = struct{}{}
					}
					i = j
					continue
				} else if strings.HasPrefix(rem, "__purust_borrow_") {
					j := i + 17
					for j < n && isWordByte(src[j]) {
						j++
					}
					if j > i+17 && j < n && src[j] == '(' {
						name := src[i+17 : j]
						name = strings.TrimSuffix(name, "_slow")
						borrows[name] = struct{}{}
					}
					i = j
					continue
				} else if strings.HasPrefix(rem, "__purust_materialize_") {
					j := i + 22
					for j < n && isWordByte(src[j]) {
						j++
					}
					if j > i+22 && j < n && src[j] == '(' {
						mats[src[i+22:j]] = struct{}{}
					}
					i = j
					continue
				}
				i++
			} else if (b == 'R' || b == 'T' || b == 'C') && (i == 0 || !isWordByte(src[i-1])) {
				if b == 'R' && strings.HasPrefix(src[i:], "Record_") {
					j := i + 7
					for j < n && isWordByte(src[j]) {
						j++
					}
					if j > i+7 {
						structs[src[i:j]] = struct{}{}
					}
					i = j
					continue
				} else if b == 'T' && strings.HasPrefix(src[i:], "TypedRecord_") {
					j := i + 12
					for j < n && isWordByte(src[j]) {
						j++
					}
					if j > i+12 {
						structs[src[i:j]] = struct{}{}
					}
					i = j
					continue
				} else if b == 'C' && strings.HasPrefix(src[i:], "ClosedRecord_a") && (i+14 == n || !isWordByte(src[i+14])) {
					structs["ClosedRecord_a"] = struct{}{}
					i += 14
					continue
				}
				i++
			} else {
				i++
			}
		}
	}
	out := make([]string, 0, len(structs)+len(gets)+len(borrows)+len(sets)+len(mats))
	for k := range structs {
		out = append(out, "S:"+k)
	}
	for k := range gets {
		out = append(out, "G:"+k)
	}
	for k := range borrows {
		out = append(out, "B:"+k)
	}
	for k := range sets {
		out = append(out, "W:"+k)
	}
	for k := range mats {
		out = append(out, "M:"+k)
	}
	return out
}
