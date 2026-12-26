// Handwritten FFI for Purust.Host.Cargo (Go native host).
package Purust_Host_Cargo

import (
	"bytes"
	"fmt"
	"io"
	"os"
	"os/exec"
	"path/filepath"
	"runtime"
	"strings"
)

func detectRustcHostTriple() string {
	out, err := exec.Command("rustc", "-vV").Output()
	if err != nil {
		return ""
	}
	for _, line := range strings.Split(string(out), "\n") {
		if strings.HasPrefix(line, "host:") {
			return strings.TrimSpace(strings.TrimPrefix(line, "host:"))
		}
	}
	return ""
}

func BuildCargoBinary(outDir string, binName string, release bool, outputPath string, quiet bool, locked bool) string {
	manifestPath := filepath.Join(outDir, "Cargo.toml")
	args := []string{"build", "--manifest-path", manifestPath, "--bin", binName}
	if release {
		args = append(args, "--release")
	}
	if locked {
		args = append(args, "--locked")
	}
	if quiet {
		args = append(args, "--quiet")
	}
	pgoGen := strings.TrimSpace(os.Getenv("PURUST_PGO_GENERATE"))
	pgoUse := strings.TrimSpace(os.Getenv("PURUST_PGO_USE"))
	targetTriple := ""
	if pgoGen != "" || pgoUse != "" {
		targetTriple = detectRustcHostTriple()
		if targetTriple != "" {
			args = append(args, "--target", targetTriple)
		}
	}

	cmd := exec.Command("cargo", args...)
	env := os.Environ()
	if os.Getenv("RUST_MIN_STACK") == "" {
		env = append(env, "RUST_MIN_STACK=33554432")
	}
	appendFlag := func(name, extra string) {
		cur := strings.TrimSpace(os.Getenv(name))
		val := extra
		if cur != "" {
			val = cur + " " + extra
		}
		env = append(env, name+"="+val)
	}
	var extraRustFlags []string
	if pgoGen != "" {
		if abs, err := filepath.Abs(pgoGen); err == nil {
			pgoGen = abs
		}
		extraRustFlags = append(extraRustFlags, "-Cprofile-generate="+pgoGen)
		curFlags := os.Getenv("RUSTFLAGS")
		hasLto := strings.Contains(curFlags, "-Clto") || strings.Contains(curFlags, "-C lto")
		if targetTriple != "" &&
			strings.TrimSpace(os.Getenv("PURUST_RELEASE_LTO")) == "fat" &&
			strings.TrimSpace(os.Getenv("PURUST_PGO_GEN_LTO")) != "fat" &&
			!hasLto {
			extraRustFlags = append(extraRustFlags, "-Clto=thin")
		}
		if runtime.GOOS == "darwin" {
			appendFlag("CFLAGS", "-fno-profile-generate")
		}
	} else if pgoUse != "" {
		if abs, err := filepath.Abs(pgoUse); err == nil {
			pgoUse = abs
		}
		extraRustFlags = append(extraRustFlags, "-Cprofile-use="+pgoUse+" -Cllvm-args=-pgo-warn-missing-function")
		if runtime.GOOS == "darwin" {
			appendFlag("CFLAGS", "-fno-profile-use")
		}
	}
	releaseStrip := strings.TrimSpace(os.Getenv("PURUST_RELEASE_STRIP"))
	if release && pgoGen == "" && (releaseStrip == "symbols" || releaseStrip == "debuginfo" || releaseStrip == "none") {
		curFlags := os.Getenv("RUSTFLAGS")
		if !strings.Contains(curFlags, "-Cstrip") && !strings.Contains(curFlags, "-C strip") {
			extraRustFlags = append(extraRustFlags, "-Cstrip="+releaseStrip)
		}
	}
	if len(extraRustFlags) > 0 {
		appendFlag("RUSTFLAGS", strings.Join(extraRustFlags, " "))
	}
	cmd.Env = env
	var stderrBuf bytes.Buffer
	var stdoutBuf bytes.Buffer
	if quiet {
		cmd.Stdout = &stdoutBuf
	} else {
		cmd.Stdout = os.Stdout
	}
	cmd.Stderr = &stderrBuf

	if err := cmd.Run(); err != nil {
		detail := strings.TrimSpace(stderrBuf.String())
		if detail == "" {
			detail = strings.TrimSpace(stdoutBuf.String())
		}
		if detail != "" {
			return fmt.Sprintf("cargo build failed:\n%s", detail)
		}
		return fmt.Sprintf("cargo build failed: %v", err)
	}
	if strings.TrimSpace(os.Getenv("PURUST_PGO_USE")) != "" && !quiet {
		lines := strings.Split(stderrBuf.String(), "\n")
		var missing []string
		for _, l := range lines {
			if strings.Contains(l, "no profile data available") {
				missing = append(missing, strings.TrimSpace(l))
			}
		}
		fmt.Fprintf(os.Stderr, "[purust] pgo: %d missing-function warnings\n", len(missing))
		for i := 0; i < len(missing) && i < 5; i++ {
			fmt.Fprintf(os.Stderr, "[purust] pgo: %s\n", missing[i])
		}
	}

	profileDir := "debug"
	if release {
		profileDir = "release"
	}
	targetDir := os.Getenv("CARGO_TARGET_DIR")
	if targetDir == "" {
		targetDir = filepath.Join(outDir, "target")
	}
	exeName := binName
	if runtime.GOOS == "windows" {
		exeName += ".exe"
	}
	builtPath := filepath.Join(targetDir, profileDir, exeName)
	if targetTriple != "" {
		builtPath = filepath.Join(targetDir, targetTriple, profileDir, exeName)
	}
	if _, err := os.Stat(builtPath); err != nil {
		return fmt.Sprintf("cargo succeeded but expected binary was not found at %s", builtPath)
	}

	dest, err := filepath.Abs(outputPath)
	if err != nil {
		return fmt.Sprintf("failed to resolve output path %s: %v", outputPath, err)
	}
	parent := filepath.Dir(dest)
	if err := os.MkdirAll(parent, 0o755); err != nil {
		return fmt.Sprintf("failed to create directory %s: %v", parent, err)
	}
	srcFile, err := os.Open(builtPath)
	if err != nil {
		return fmt.Sprintf("failed to open built binary %s: %v", builtPath, err)
	}
	defer srcFile.Close()

	tmpFile, err := os.CreateTemp(parent, ".purust-bin-*")
	if err != nil {
		return fmt.Sprintf("failed to create temporary binary in %s: %v", parent, err)
	}
	tmpPath := tmpFile.Name()
	if _, err := io.Copy(tmpFile, srcFile); err != nil {
		tmpFile.Close()
		os.Remove(tmpPath)
		return fmt.Sprintf("failed to copy binary to %s: %v", outputPath, err)
	}
	if err := tmpFile.Close(); err != nil {
		os.Remove(tmpPath)
		return fmt.Sprintf("failed to close temporary binary: %v", err)
	}
	if err := os.Chmod(tmpPath, 0o755); err != nil {
		os.Remove(tmpPath)
		return fmt.Sprintf("failed to chmod binary %s: %v", outputPath, err)
	}
	if err := os.Rename(tmpPath, dest); err != nil {
		os.Remove(tmpPath)
		return fmt.Sprintf("failed to install executable at %s: %v", outputPath, err)
	}
	return ""
}
