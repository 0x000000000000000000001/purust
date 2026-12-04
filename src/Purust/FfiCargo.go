package Purust_FfiCargo

import (
	"encoding/json"
	"errors"
	"fmt"
	"os"
	"regexp"
	"sort"
	"strings"
	"syscall"
)

var (
	reCrateName   = regexp.MustCompile(`^[a-z][a-z0-9_-]*$`)
	reExactSemver = regexp.MustCompile(`^=(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)\.(0|[1-9][0-9]*)$`)
	reFeatureName = regexp.MustCompile(`^[a-zA-Z0-9_][a-zA-Z0-9_+.-]*$`)
)

func LoadFfiCargo(ffiPath string) string {
	path := ffiPath + ".cargo.json"
	data, err := os.ReadFile(path)
	if err != nil {
		if errors.Is(err, os.ErrNotExist) || errors.Is(err, syscall.ENOENT) {
			return ""
		}
		panic(err)
	}
	fail := func(msg string) {
		panic(fmt.Errorf("Invalid FFI Cargo declaration %s: %s", path, msg))
	}
	var decl map[string]any
	if err := json.Unmarshal(data, &decl); err != nil || decl == nil {
		fail("invalid JSON")
	}
	for k := range decl {
		if k != "schema" && k != "dependencies" {
			fail("expected only schema, dependencies")
		}
	}
	schemaVal, ok := decl["schema"].(float64)
	depsRaw, depsOk := decl["dependencies"].(map[string]any)
	if !ok || schemaVal != 1 || !depsOk || depsRaw == nil {
		fail("expected schema 1 and a dependencies object")
	}
	reserved := map[string]bool{
		"purust-core": true,
		"perceus-ptr": true,
		"fancy-regex": true,
		"mimalloc":    true,
		"tokio":       true,
	}
	names := make([]string, 0, len(depsRaw))
	for k := range depsRaw {
		names = append(names, k)
	}
	sort.Strings(names)

	seenNorm := map[string]bool{}
	var out strings.Builder
	for _, name := range names {
		if !reCrateName.MatchString(name) {
			fail("unsupported crate name: " + name)
		}
		norm := strings.ReplaceAll(name, "_", "-")
		if reserved[norm] || strings.HasPrefix(norm, "purs-") {
			fail("reserved dependency: " + name)
		}
		if seenNorm[norm] {
			fail("colliding dependency: " + name)
		}
		seenNorm[norm] = true

		dep, ok := depsRaw[name].(map[string]any)
		if !ok || dep == nil {
			fail("expected only version, features, default-features")
		}
		for k := range dep {
			if k != "version" && k != "features" && k != "default-features" {
				fail("expected only version, features, default-features")
			}
		}
		ver, ok := dep["version"].(string)
		if !ok || !reExactSemver.MatchString(ver) {
			fail(name + ": version must be an exact stable =major.minor.patch")
		}
		verJSON, _ := json.Marshal(ver)
		fields := []string{"version = " + string(verJSON)}
		if df, exists := dep["default-features"]; exists {
			b, ok := df.(bool)
			if !ok {
				fail(name + ": default-features must be boolean")
			}
			if b {
				fields = append(fields, "default-features = true")
			} else {
				fields = append(fields, "default-features = false")
			}
		}
		if featRaw, exists := dep["features"]; exists {
			arr, ok := featRaw.([]any)
			if !ok {
				fail(name + ": expected distinct feature names")
			}
			seenFeat := map[string]bool{}
			encoded := make([]string, len(arr))
			for i, item := range arr {
				s, ok := item.(string)
				if !ok || !reFeatureName.MatchString(s) || seenFeat[s] {
					fail(name + ": expected distinct feature names")
				}
				seenFeat[s] = true
				eb, _ := json.Marshal(s)
				encoded[i] = string(eb)
			}
			fields = append(fields, "features = ["+strings.Join(encoded, ", ")+"]")
		}
		fmt.Fprintf(&out, "%s = { %s }\n", name, strings.Join(fields, ", "))
	}
	return out.String()
}
