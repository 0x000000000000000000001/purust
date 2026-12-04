package Purust_ForeignTypes

import (
	"regexp"
	"strings"
)

var (
	reForeignData = regexp.MustCompile(`(?m)^foreign\s+import\s+data\s+([A-Z][A-Za-z0-9_']*)\s*(?:::|∷)`)
	rePubUse      = regexp.MustCompile(`\bpub\s+use\s+([^;]+);`)
	reAsSep       = regexp.MustCompile(`\s+as\s+|::`)
)

func declarations(source string) []string {
	var clean strings.Builder
	clean.Grow(len(source))
	n := len(source)
	i := 0
	for i < n {
		if strings.HasPrefix(source[i:], "--") {
			for i < n && source[i] != '\n' {
				i++
			}
		} else if strings.HasPrefix(source[i:], "{-") {
			i += 2
			depth := 1
			for i < n && depth > 0 {
				if strings.HasPrefix(source[i:], "{-") {
					depth++
					i += 2
				} else if strings.HasPrefix(source[i:], "-}") {
					depth--
					i += 2
				} else {
					if source[i] == '\n' {
						clean.WriteByte('\n')
					}
					i++
				}
			}
		} else if source[i] == '"' {
			triple := strings.HasPrefix(source[i:], `"""`)
			if triple {
				i += 3
			} else {
				i++
			}
			for i < n {
				if triple && strings.HasPrefix(source[i:], `"""`) {
					i += 3
					break
				}
				if !triple && source[i] == '"' {
					i++
					break
				}
				if !triple && source[i] == '\\' {
					i++
				}
				if i < n && source[i] == '\n' {
					clean.WriteByte('\n')
				}
				i++
			}
			clean.WriteByte(' ')
		} else {
			clean.WriteByte(source[i])
			i++
		}
	}
	matches := reForeignData.FindAllStringSubmatch(clean.String(), -1)
	out := make([]string, len(matches))
	for idx, m := range matches {
		out[idx] = m[1]
	}
	return out
}

func nativeName(name string) string {
	return strings.ReplaceAll(name, "'", "_prime")
}

func nativeDefinition(rust, name string) bool {
	n := nativeName(name)
	esc := regexp.QuoteMeta(n)
	re := regexp.MustCompile(`\b(?:struct|enum|type|trait)\s+` + esc + `\b`)
	if re.MatchString(rust) {
		return true
	}
	for _, m := range rePubUse.FindAllStringSubmatch(rust, -1) {
		body := strings.ReplaceAll(strings.ReplaceAll(m[1], "{", ""), "}", "")
		for _, part := range strings.Split(body, ",") {
			segs := reAsSep.Split(strings.TrimSpace(part), -1)
			if len(segs) > 0 && segs[len(segs)-1] == n {
				return true
			}
		}
	}
	return false
}

func ForeignTypeForwards(source string, rust string) string {
	decls := declarations(source)
	parts := make([]string, len(decls))
	for i, name := range decls {
		if nativeDefinition(rust, name) {
			parts[i] = "// Native FFI type declaration: " + name + "\n"
		} else {
			parts[i] = "// Opaque FFI declaration only: no native values can be constructed.\n#[derive(Clone, Debug)]\npub enum " + nativeName(name) + " {}\n"
		}
	}
	return strings.Join(parts, "\n")
}

func ForeignUnboundTypes(source string, rust string) []string {
	decls := declarations(source)
	seen := make(map[string]bool, len(decls))
	out := make([]string, 0, len(decls))
	for _, name := range decls {
		if seen[name] {
			continue
		}
		seen[name] = true
		if !nativeDefinition(rust, name) {
			out = append(out, name)
		}
	}
	return out
}
