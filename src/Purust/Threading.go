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

func ownershipWithPrefix(code string, arcHelperPrefix string) string {
	s := strings.ReplaceAll(code, "use std::rc::{Rc, Weak};", "use std::sync::{Arc as Rc, Weak};")
	s = strings.ReplaceAll(s, "use std::rc::{Weak, Rc};", "use std::sync::{Weak, Arc as Rc};")
	s = strings.ReplaceAll(s, "use std::rc::Rc;", "use std::sync::Arc as Rc;")
	s = strings.ReplaceAll(s, "use std::rc::Weak;", "use std::sync::Weak;")
	s = strings.ReplaceAll(s, "std::rc::Rc::try_unwrap(", arcHelperPrefix+"arc_try_unwrap_fast(")
	s = strings.ReplaceAll(s, "std::rc::Rc::get_mut(", arcHelperPrefix+"arc_get_mut_fast(")
	s = strings.ReplaceAll(s, "std::rc::Rc::unwrap_or_clone(", arcHelperPrefix+"arc_unwrap_or_clone_fast(")
	s = strings.ReplaceAll(s, "std::rc::Rc", "std::sync::Arc")
	s = strings.ReplaceAll(s, "std::rc::Weak", "std::sync::Weak")
	return replaceStaticBounds(s)
}

func ThreadedRust(source string) string {
	return mapCode(source, func(code string) string {
		return ownershipWithPrefix(code, "purust_core::")
	})
}

func isSimpleIdent(s string) bool {
	if len(s) == 0 {
		return false
	}
	for i := 0; i < len(s); i++ {
		if !isWordByte(s[i]) {
			return false
		}
	}
	return true
}

func isPerceusTarget(modKey string, perceusSet map[string]struct{}, raw string) bool {
	t := strings.TrimSpace(raw)
	t = strings.TrimPrefix(t, "super::")
	if strings.HasPrefix(t, "Purs_") {
		rest := t[5:]
		sep := strings.Index(rest, "::")
		if sep < 0 {
			return false
		}
		m := rest[:sep]
		ty := strings.TrimSpace(rest[sep+2:])
		if isSimpleIdent(m) && isSimpleIdent(ty) {
			_, ok := perceusSet[m+"::"+ty]
			return ok
		}
		return false
	}
	ty := t
	if strings.HasPrefix(t, "crate::") {
		ty = strings.TrimSpace(t[7:])
	} else if strings.HasPrefix(t, "self::") {
		ty = strings.TrimSpace(t[6:])
	}
	if isSimpleIdent(ty) {
		_, ok := perceusSet[modKey+"::"+ty]
		return ok
	}
	return false
}

var keepRcNewPrefixes = []string{
	"::Shared(", "Value::Class(", "Value::ClassShared(", "PurustShared::from_rc(",
	"Value::Array(", "Value::IntArray(", "Value::Int32Array(",
	"Value::NumberArray(", "Value::Float32Array(", "Value::NativeRecord(", "Value::NativeArray(",
	"PurustSTBuf::Boxed(",
}

var keepRcNewArgs = []string{"std::vec::Vec", "vec!", "Vec::"}

func rewriteAdtNewCalls(code string) string {
	const needle = "std::rc::Rc::new("
	if !strings.Contains(code, needle) {
		return code
	}
	var b strings.Builder
	b.Grow(len(code) + 64)
	pos := 0
	for {
		rel := strings.Index(code[pos:], needle)
		if rel < 0 {
			b.WriteString(code[pos:])
			break
		}
		idx := pos + rel
		b.WriteString(code[pos:idx])
		startBefore := idx - 24
		if startBefore < 0 {
			startBefore = 0
		}
		before := code[startBefore:idx]
		after := code[idx+len(needle):]
		keep := false
		for _, p := range keepRcNewPrefixes {
			if strings.HasSuffix(before, p) {
				keep = true
				break
			}
		}
		if !keep {
			for _, a := range keepRcNewArgs {
				if strings.HasPrefix(after, a) {
					keep = true
					break
				}
			}
		}
		if keep {
			b.WriteString(needle)
		} else {
			b.WriteString("purust_core::adt_new(")
		}
		pos = idx + len(needle)
	}
	return b.String()
}

func extractExplicitRcNewTarget(after string) (string, bool) {
	s := strings.TrimLeft(after, " \t\n\r")
	prefix := ""
	rest := s
	for _, p := range []string{"super::", "crate::", "self::"} {
		if strings.HasPrefix(rest, p) {
			prefix = p
			rest = rest[len(p):]
			break
		}
	}
	hasCtorFollow := func(tail string) bool {
		return strings.HasPrefix(tail, "::") || strings.HasPrefix(strings.TrimLeft(tail, " \t\n\r"), "{")
	}
	if strings.HasPrefix(rest, "Purs_") {
		afterPurs := rest[5:]
		sep := strings.Index(afterPurs, "::")
		if sep < 0 {
			return "", false
		}
		m := afterPurs[:sep]
		if !isSimpleIdent(m) {
			return "", false
		}
		afterMod := afterPurs[sep+2:]
		tyLen := 0
		for tyLen < len(afterMod) && isWordByte(afterMod[tyLen]) {
			tyLen++
		}
		if tyLen == 0 || !hasCtorFollow(afterMod[tyLen:]) {
			return "", false
		}
		return prefix + "Purs_" + m + "::" + afterMod[:tyLen], true
	}
	tyLen := 0
	for tyLen < len(rest) && isWordByte(rest[tyLen]) {
		tyLen++
	}
	if tyLen == 0 || !hasCtorFollow(rest[tyLen:]) {
		return "", false
	}
	return prefix + rest[:tyLen], true
}

func rewritePerceusAdtNewCalls(modKey string, perceusSet map[string]struct{}, code string) string {
	const needle = "std::rc::Rc::new("
	if !strings.Contains(code, needle) {
		return code
	}
	var b strings.Builder
	b.Grow(len(code) + 64)
	pos := 0
	for {
		rel := strings.Index(code[pos:], needle)
		if rel < 0 {
			b.WriteString(code[pos:])
			break
		}
		idx := pos + rel
		b.WriteString(code[pos:idx])
		startBefore := idx - 24
		if startBefore < 0 {
			startBefore = 0
		}
		before := code[startBefore:idx]
		after := code[idx+len(needle):]
		keepPrefix := false
		for _, p := range keepRcNewPrefixes {
			if strings.HasSuffix(before, p) {
				keepPrefix = true
				break
			}
		}
		usePerceus := false
		if !keepPrefix {
			if target, ok := extractExplicitRcNewTarget(after); ok && isPerceusTarget(modKey, perceusSet, target) {
				usePerceus = true
			}
		}
		if usePerceus {
			b.WriteString("purust_core::adt_new(")
		} else {
			b.WriteString(needle)
		}
		pos = idx + len(needle)
	}
	return b.String()
}

func rewriteConstOnceCells(code string) string {
	const head = "std::thread_local! { static __PURUST_CONST_"
	if !strings.Contains(code, head) {
		return code
	}
	var b strings.Builder
	b.Grow(len(code) + 128)
	pos := 0
	for {
		rel := strings.Index(code[pos:], head)
		if rel < 0 {
			b.WriteString(code[pos:])
			break
		}
		idx := pos + rel
		b.WriteString(code[pos:idx])
		kindStart := idx + len(head)
		kind := ""
		if strings.HasPrefix(code[kindStart:], "CTOR: std::cell::OnceCell<") {
			kind = "CTOR"
		} else if strings.HasPrefix(code[kindStart:], "REC: std::cell::OnceCell<") {
			kind = "REC"
		}
		if kind == "" {
			b.WriteString(head)
			pos = kindStart
			continue
		}
		cellName := "__PURUST_CONST_" + kind
		tyStart := kindStart + len(kind) + len(": std::cell::OnceCell<")
		mid := "> = const { std::cell::OnceCell::new() }; } " + cellName + ".with(|__slot| __slot.get_or_init(|| { "
		midRel := strings.Index(code[tyStart:], mid)
		if midRel < 0 {
			b.WriteString(head)
			pos = kindStart
			continue
		}
		ty := code[tyStart : tyStart+midRel]
		if strings.Contains(ty, "\n") {
			b.WriteString(head)
			pos = kindStart
			continue
		}
		exprStart := tyStart + midRel + len(mid)
		depth := 1
		i := exprStart
		for i < len(code) && depth > 0 {
			if code[i] == '"' {
				i++
				for i < len(code) {
					if code[i] == '\\' {
						i += 2
					} else if code[i] == '"' {
						i++
						break
					} else {
						i++
					}
				}
				continue
			}
			if code[i] == '\'' {
				if m := reCharLit.FindStringIndex(code[i:]); m != nil {
					i += m[1]
					continue
				}
			}
			if code[i] == '{' {
				depth++
			} else if code[i] == '}' {
				depth--
			}
			if depth > 0 {
				i++
			}
		}
		const tail = "}).clone())"
		if depth != 0 || !strings.HasPrefix(code[i:], tail) {
			b.WriteString(head)
			pos = kindStart
			continue
		}
		expr := rewriteConstOnceCells(code[exprStart:i])
		b.WriteString("static ")
		b.WriteString(cellName)
		b.WriteString(": std::sync::OnceLock<")
		b.WriteString(ty)
		b.WriteString("> = std::sync::OnceLock::new(); ")
		b.WriteString(cellName)
		b.WriteString(".get_or_init(|| purust_core::module_values::with_immortal_heap(|| { let __v = { ")
		b.WriteString(expr)
		b.WriteString(" }; purust_core::PurustFreeze::freeze_immortal(&__v); __v })).clone()")
		pos = i + len(tail)
	}
	return b.String()
}

func isFreezableCellType(ty string) bool {
	if strings.HasPrefix(ty, "perceus_ptr::PerceusPtr<") && strings.HasSuffix(ty, ">") {
		inner := ty[len("perceus_ptr::PerceusPtr<") : len(ty)-1]
		return !strings.ContainsAny(inner, "<\n")
	}
	if ty == "purust_core::Value" || ty == "purust_core::PursString" || ty == "purust_core::PurustRecord" {
		return true
	}
	if strings.HasPrefix(ty, "purust_core::Record_") {
		return isSimpleIdent(ty[len("purust_core::Record_"):])
	}
	return false
}

func transformGeneratedPerceus(modKey string, perceusSet map[string]struct{}, rewriteNew bool, code string) string {
	s := code
	if strings.Contains(s, "purust_core::purust_impl_adt!(") {
		const m = "purust_core::purust_impl_adt!("
		var b strings.Builder
		b.Grow(len(s) + 64)
		pos := 0
		for {
			rel := strings.Index(s[pos:], m)
			if rel < 0 {
				b.WriteString(s[pos:])
				break
			}
			idx := pos + rel
			b.WriteString(s[pos:idx])
			start := idx + len(m)
			endRel := strings.Index(s[start:], ");")
			if endRel >= 0 {
				ty := strings.TrimSpace(s[start : start+endRel])
				if _, ok := perceusSet[modKey+"::"+ty]; isSimpleIdent(ty) && ok {
					b.WriteString("purust_core::purust_impl_perceus_adt!(")
					b.WriteString(ty)
					b.WriteString(");")
				} else {
					b.WriteString(s[idx : start+endRel+2])
				}
				pos = start + endRel + 2
			} else {
				b.WriteString(m)
				pos = start
			}
		}
		s = b.String()
	}
	if strings.Contains(s, "purust_core::purust_impl_arena_adt!(") {
		const m = "purust_core::purust_impl_arena_adt!("
		var b strings.Builder
		b.Grow(len(s) + 64)
		pos := 0
		for {
			rel := strings.Index(s[pos:], m)
			if rel < 0 {
				b.WriteString(s[pos:])
				break
			}
			idx := pos + rel
			b.WriteString(s[pos:idx])
			start := idx + len(m)
			endRel := strings.Index(s[start:], ");")
			if endRel >= 0 {
				ty := strings.TrimSpace(s[start : start+endRel])
				if _, ok := perceusSet[modKey+"::"+ty]; isSimpleIdent(ty) && ok {
					b.WriteString("purust_core::purust_impl_perceus_arena_adt!(")
					b.WriteString(ty)
					b.WriteString(");")
				} else {
					b.WriteString(s[idx : start+endRel+2])
				}
				pos = start + endRel + 2
			} else {
				b.WriteString(m)
				pos = start
			}
		}
		s = b.String()
	}
	if strings.Contains(s, "std::rc::Rc<") {
		const m = "std::rc::Rc<"
		var b strings.Builder
		b.Grow(len(s) + 128)
		pos := 0
		for {
			rel := strings.Index(s[pos:], m)
			if rel < 0 {
				b.WriteString(s[pos:])
				break
			}
			idx := pos + rel
			b.WriteString(s[pos:idx])
			start := idx + len(m)
			endRel := strings.IndexByte(s[start:], '>')
			if endRel >= 0 {
				inner := s[start : start+endRel]
				if !strings.ContainsAny(inner, "<\n") && isPerceusTarget(modKey, perceusSet, inner) {
					b.WriteString("perceus_ptr::PerceusPtr<")
					b.WriteString(inner)
					b.WriteByte('>')
					pos = start + endRel + 1
					continue
				}
			}
			b.WriteString(m)
			pos = start
		}
		s = b.String()
	}
	for _, pair := range [][2]string{
		{".unwrap_class_shared::<", ".unwrap_class_perceus::<"},
		{".into_class_shared::<", ".into_class_perceus::<"},
	} {
		needle, repl := pair[0], pair[1]
		if !strings.Contains(s, needle) {
			continue
		}
		var b strings.Builder
		b.Grow(len(s) + 64)
		pos := 0
		for {
			rel := strings.Index(s[pos:], needle)
			if rel < 0 {
				b.WriteString(s[pos:])
				break
			}
			idx := pos + rel
			b.WriteString(s[pos:idx])
			start := idx + len(needle)
			endRel := strings.IndexByte(s[start:], '>')
			if endRel >= 0 {
				inner := s[start : start+endRel]
				if !strings.ContainsAny(inner, "<\n") && isPerceusTarget(modKey, perceusSet, inner) {
					b.WriteString(repl)
					b.WriteString(inner)
					b.WriteByte('>')
					pos = start + endRel + 1
					continue
				}
			}
			b.WriteString(needle)
			pos = start
		}
		s = b.String()
	}
	if rewriteNew {
		s = rewriteAdtNewCalls(s)
	} else {
		s = rewritePerceusAdtNewCalls(modKey, perceusSet, s)
	}
	if strings.Contains(s, "std::thread_local!") {
		const tlHead = "std::thread_local! { static "
		if strings.Contains(s, tlHead) {
			var b strings.Builder
			b.Grow(len(s) + 64)
			pos := 0
			for {
				rel := strings.Index(s[pos:], tlHead)
				if rel < 0 {
					b.WriteString(s[pos:])
					break
				}
				idx := pos + rel
				b.WriteString(s[pos:idx])
				nameStart := idx + len(tlHead)
				ok := false
				if colRel := strings.Index(s[nameStart:], ": perceus_ptr::PerceusPtr<"); colRel >= 0 {
					cellName := s[nameStart : nameStart+colRel]
					if isSimpleIdent(cellName) {
						tyStart := nameStart + colRel + len(": perceus_ptr::PerceusPtr<")
						if midRel := strings.Index(s[tyStart:], "> = purust_core::adt_new("); midRel >= 0 {
							ty := s[tyStart : tyStart+midRel]
							if !strings.ContainsAny(ty, "<\n") {
								exprStart := tyStart + midRel + len("> = purust_core::adt_new(")
								if exprRel := strings.Index(s[exprStart:], "); }"); exprRel >= 0 {
									expr := s[exprStart : exprStart+exprRel]
									if !strings.ContainsAny(expr, ";\n") {
										after := exprStart + exprRel + len("); }")
										ws := after
										for ws < len(s) && (s[ws] == ' ' || s[ws] == '\t' || s[ws] == '\n' || s[ws] == '\r') {
											ws++
										}
										withTail := cellName + ".with(std::rc::Rc::clone)"
										if strings.HasPrefix(s[ws:], withTail) {
											b.WriteString("static ")
											b.WriteString(cellName)
											b.WriteString(": std::sync::OnceLock<perceus_ptr::PerceusPtr<")
											b.WriteString(ty)
											b.WriteString(">> = std::sync::OnceLock::new(); ")
											b.WriteString(cellName)
											b.WriteString(".get_or_init(|| purust_core::module_values::with_immortal_heap(|| perceus_ptr::PerceusPtr::new_immortal(")
											b.WriteString(expr)
											b.WriteString("))).clone()")
											pos = ws + len(withTail)
											ok = true
										}
									}
								}
							}
						}
					}
				}
				if !ok {
					b.WriteString(tlHead)
					pos = nameStart
				}
			}
			s = b.String()
		}
		const boxHead = "std::thread_local! { static __PURUST_BOXED: [purust_core::Value; "
		const boxTail = " ]; } __PURUST_BOXED.with(|arr| arr[self as usize].clone())"
		if strings.Contains(s, boxHead) {
			var b strings.Builder
			b.Grow(len(s) + 64)
			pos := 0
			for {
				rel := strings.Index(s[pos:], boxHead)
				if rel < 0 {
					b.WriteString(s[pos:])
					break
				}
				idx := pos + rel
				b.WriteString(s[pos:idx])
				cntStart := idx + len(boxHead)
				ok := false
				if cntRel := strings.Index(s[cntStart:], "] = [ "); cntRel >= 0 {
					cnt := s[cntStart : cntStart+cntRel]
					itemsStart := cntStart + cntRel + len("] = [ ")
					if itemsRel := strings.Index(s[itemsStart:], boxTail); itemsRel >= 0 {
						items := strings.ReplaceAll(s[itemsStart:itemsStart+itemsRel], "purust_core::adt_new(", "purust_core::adt_immortal(")
						b.WriteString("static __PURUST_BOXED: std::sync::OnceLock<[purust_core::Value; ")
						b.WriteString(cnt)
						b.WriteString("]> = std::sync::OnceLock::new(); __PURUST_BOXED.get_or_init(|| purust_core::module_values::with_immortal_heap(|| [ ")
						b.WriteString(items)
						b.WriteString(" ]))[self as usize].clone()")
						pos = itemsStart + itemsRel + len(boxTail)
						ok = true
					}
				}
				if !ok {
					b.WriteString(boxHead)
					pos = cntStart
				}
			}
			s = b.String()
		}
	}
	if strings.Contains(s, "static __PURUST_MODULE_VALUE: purust_core::module_values::Cell<") {
		const mvHead = "static __PURUST_MODULE_VALUE: purust_core::module_values::Cell<"
		const mvMid = "> = purust_core::module_values::Cell::new();\nlet slot = &__PURUST_MODULE_VALUE;\n"
		var b strings.Builder
		b.Grow(len(s) + 64)
		pos := 0
		for {
			rel := strings.Index(s[pos:], mvHead)
			if rel < 0 {
				b.WriteString(s[pos:])
				break
			}
			idx := pos + rel
			b.WriteString(s[pos:idx])
			tyStart := idx + len(mvHead)
			if midRel := strings.Index(s[tyStart:], mvMid); midRel >= 0 {
				ty := s[tyStart : tyStart+midRel]
				lineStart := tyStart + midRel + len(mvMid)
				lineEnd := len(s)
				if nlRel := strings.IndexByte(s[lineStart:], '\n'); nlRel >= 0 {
					lineEnd = lineStart + nlRel
				}
				line := s[lineStart:lineEnd]
				if !strings.Contains(ty, "\n") && isFreezableCellType(ty) {
					if getRel := strings.Index(line, "slot.get_or_init("); getRel >= 0 {
						b.WriteString(s[idx : lineStart+getRel])
						b.WriteString("slot.get_or_init_immortal(")
						pos = lineStart + getRel + len("slot.get_or_init(")
						continue
					}
				}
			}
			b.WriteString(mvHead)
			pos = tyStart
		}
		s = b.String()
	}
	if strings.Contains(s, "std::rc::Rc::") {
		s = strings.ReplaceAll(s, ".with(std::rc::Rc::clone)", ".with(purust_core::adt_clone)")
		s = strings.ReplaceAll(s, "std::rc::Rc::clone(", "purust_core::adt_clone(")
		s = strings.ReplaceAll(s, "std::rc::Rc::make_mut(", "purust_core::adt_make_mut(")
		s = strings.ReplaceAll(s, "std::rc::Rc::strong_count(", "purust_core::adt_strong_count(")
		s = strings.ReplaceAll(s, "std::rc::Rc::ptr_eq(", "purust_core::adt_ptr_eq(")
	}
	return ownershipWithPrefix(s, "purust_core::")
}

func findLineMarker(source, line string) int {
	if strings.HasPrefix(source, line+"\n") {
		return 0
	}
	if idx := strings.Index(source, "\n"+line+"\n"); idx >= 0 {
		return idx + 1
	}
	return -1
}

func splitUserFfi(source string) (string, string, string) {
	if start := findLineMarker(source, "mod __purust_ffi {"); start >= 0 {
		const endM = "\n} // __purust_ffi_end"
		if rel := strings.Index(source[start:], endM); rel >= 0 {
			end := start + rel + len(endM)
			return source[:start], source[start:end], source[end:]
		}
	}
	if start := findLineMarker(source, "// __PURUST_FFI_BEGIN__"); start >= 0 {
		const endM = "\n// __PURUST_FFI_END__"
		if rel := strings.Index(source[start:], endM); rel >= 0 {
			end := start + rel + len(endM)
			return source[:start], source[start:end], source[end:]
		}
	}
	return source, "", ""
}

func ThreadedModuleRust(modKey string, perceusTypes []string, upgradeFfiRc bool, source string) string {
	if len(perceusTypes) == 0 {
		return ThreadedRust(source)
	}
	perceusSet := make(map[string]struct{}, len(perceusTypes))
	for _, t := range perceusTypes {
		perceusSet[t] = struct{}{}
	}
	preFfi, userFfi, postFfi := splitUserFfi(source)
	var out strings.Builder
	out.Grow(len(source) + 256)
	out.WriteString(rewriteConstOnceCells(mapCode(preFfi, func(code string) string {
		return transformGeneratedPerceus(modKey, perceusSet, true, code)
	})))
	if len(userFfi) > 0 {
		out.WriteString(mapCode(userFfi, func(code string) string {
			if !upgradeFfiRc {
				return ownershipWithPrefix(code, "purust_core::")
			}
			c := code
			if strings.Contains(c, "use std::rc::Rc;") {
				c = strings.ReplaceAll(c, "use std::rc::Rc;", "use ::perceus_ptr::PerceusPtr as Rc;")
			}
			return transformGeneratedPerceus(modKey, perceusSet, false, c)
		}))
	}
	if len(postFfi) > 0 {
		out.WriteString(rewriteConstOnceCells(mapCode(postFfi, func(code string) string {
			return transformGeneratedPerceus(modKey, perceusSet, false, code)
		})))
	}
	return out.String()
}

const threadedFuncAdaptersStorage = "    const SHARDS: usize = 64;\n" +
	"    #[repr(align(64))]\n" +
	"    struct AdapterShard {\n" +
	"        count: std::sync::atomic::AtomicUsize,\n" +
	"        map: std::sync::RwLock<HashMap<usize, std::boxed::Box<dyn std::any::Any + Send + Sync>>>,\n" +
	"    }\n" +
	"    static GLOBAL_COUNT: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);\n" +
	"    static TABLE: std::sync::OnceLock<std::boxed::Box<[AdapterShard; SHARDS]>> = std::sync::OnceLock::new();\n" +
	"    #[inline(always)]\n" +
	"    fn shard_idx(ptr: usize) -> usize {\n" +
	"        ((ptr >> 5).wrapping_mul(0x9e37_79b9_7f4a_7c15usize)) & (SHARDS - 1)\n" +
	"    }\n" +
	"    #[inline]\n" +
	"    fn table() -> &'static [AdapterShard; SHARDS] {\n" +
	"        TABLE.get_or_init(|| {\n" +
	"            std::boxed::Box::new(std::array::from_fn(|_| AdapterShard {\n" +
	"                count: std::sync::atomic::AtomicUsize::new(0),\n" +
	"                map: std::sync::RwLock::new(HashMap::new()),\n" +
	"            }))\n" +
	"        })\n" +
	"    }\n" +
	"    #[inline]\n" +
	"    pub fn insert(ptr: usize, orig: std::boxed::Box<dyn std::any::Any + Send + Sync>) {\n" +
	"        let shard = &table()[shard_idx(ptr)];\n" +
	"        let old = if let Ok(mut map) = shard.map.write() {\n" +
	"            let prev = map.insert(ptr, orig);\n" +
	"            if prev.is_none() {\n" +
	"                shard.count.fetch_add(1, std::sync::atomic::Ordering::Release);\n" +
	"                GLOBAL_COUNT.fetch_add(1, std::sync::atomic::Ordering::Release);\n" +
	"            }\n" +
	"            prev\n" +
	"        } else {\n" +
	"            None\n" +
	"        };\n" +
	"        drop(old);\n" +
	"    }\n" +
	"    #[inline]\n" +
	"    pub fn get_cloned<F: Clone + Send + Sync + 'static>(ptr: usize) -> Option<F> {\n" +
	"        if GLOBAL_COUNT.load(std::sync::atomic::Ordering::Acquire) == 0 {\n" +
	"            return None;\n" +
	"        }\n" +
	"        let shard = &table()[shard_idx(ptr)];\n" +
	"        if shard.count.load(std::sync::atomic::Ordering::Acquire) == 0 {\n" +
	"            return None;\n" +
	"        }\n" +
	"        let map = shard.map.read().ok()?;\n" +
	"        map.get(&ptr).and_then(|b| b.downcast_ref::<F>()).cloned()\n" +
	"    }\n" +
	"    #[inline]\n" +
	"    pub fn remove(ptr: usize) {\n" +
	"        if GLOBAL_COUNT.load(std::sync::atomic::Ordering::Acquire) == 0 {\n" +
	"            return;\n" +
	"        }\n" +
	"        let shard = &table()[shard_idx(ptr)];\n" +
	"        if shard.count.load(std::sync::atomic::Ordering::Acquire) == 0 {\n" +
	"            return;\n" +
	"        }\n" +
	"        let removed = if let Ok(mut map) = shard.map.write() {\n" +
	"            let prev = map.remove(&ptr);\n" +
	"            if prev.is_some() {\n" +
	"                GLOBAL_COUNT.fetch_sub(1, std::sync::atomic::Ordering::Release);\n" +
	"                shard.count.fetch_sub(1, std::sync::atomic::Ordering::Release);\n" +
	"            }\n" +
	"            prev\n" +
	"        } else {\n" +
	"            None\n" +
	"        };\n" +
	"        drop(removed);\n" +
	"    }"

func rewriteThreadedFuncAdapters(source string) string {
	const startMarker = "    // __PURUST_FUNC_ADAPTERS_STORAGE_BEGIN__\n"
	const endMarker = "    // __PURUST_FUNC_ADAPTERS_STORAGE_END__"
	startIdx := strings.Index(source, startMarker)
	if startIdx < 0 {
		return source
	}
	relEnd := strings.Index(source[startIdx+len(startMarker):], endMarker)
	if relEnd < 0 {
		return source
	}
	endIdx := startIdx + len(startMarker) + relEnd + len(endMarker)
	return source[:startIdx] + threadedFuncAdaptersStorage + "\n" + source[endIdx:]
}

func ThreadedPrelude(source string) string {
	return rewriteThreadedFuncAdapters(mapCode(source, func(code string) string {
		s := ownershipWithPrefix(code, "crate::")
		s = strings.ReplaceAll(s, ") -> R>),", ") -> R + Send + Sync>),")
		s = strings.ReplaceAll(s, "dyn std::any::Any>", "dyn std::any::Any + Send + Sync>")
		s = strings.ReplaceAll(
			s,
			"std::thread_local! { static EMPTY: UnknownType = Value::Array(std::sync::Arc::new(Vec::new())); }",
			"std::thread_local! { static EMPTY: UnknownType = crate::module_values::with_immortal_heap(|| Value::Array(std::sync::Arc::new(Vec::new()))); }",
		)
		return s
	}))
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
		if b >= 'A' && b <= 'Z' && (i == 0 || !isWordByte(source[i-1])) {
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
	mutated := make(map[string]struct{}, 32)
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
						name := src[i:j]
						structs[name] = struct{}{}
						if strings.HasPrefix(src[j:], "::make_mut_in_value(") {
							mutated[name] = struct{}{}
						}
					}
					i = j
					continue
				} else if b == 'T' && strings.HasPrefix(src[i:], "TypedRecord_") {
					j := i + 12
					for j < n && isWordByte(src[j]) {
						j++
					}
					if j > i+12 {
						name := src[i:j]
						structs[name] = struct{}{}
						if strings.HasPrefix(src[j:], "::make_mut_in_value(") {
							mutated[name] = struct{}{}
						}
					}
					i = j
					continue
				} else if b == 'C' && strings.HasPrefix(src[i:], "ClosedRecord_a") && (i+14 == n || !isWordByte(src[i+14])) {
					structs["ClosedRecord_a"] = struct{}{}
					if strings.HasPrefix(src[i+14:], "::make_mut_in_value(") {
						mutated["ClosedRecord_a"] = struct{}{}
					}
					i += 14
					continue
				}
				i++
			} else {
				i++
			}
		}
	}
	out := make([]string, 0, len(structs)+len(gets)+len(borrows)+len(sets)+len(mats)+len(mutated))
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
	for k := range mutated {
		out = append(out, "U:"+k)
	}
	return out
}
