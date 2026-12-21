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

func BuildCargoBinary(outDir string, binName string, release bool, outputPath string, quiet bool) string {
	manifestPath := filepath.Join(outDir, "Cargo.toml")
	args := []string{"build", "--manifest-path", manifestPath, "--bin", binName}
	if release {
		args = append(args, "--release")
	}
	if quiet {
		args = append(args, "--quiet")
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
	if pgoGen := strings.TrimSpace(os.Getenv("PURUST_PGO_GENERATE")); pgoGen != "" {
		if abs, err := filepath.Abs(pgoGen); err == nil {
			pgoGen = abs
		}
		appendFlag("RUSTFLAGS", "-Cprofile-generate="+pgoGen)
		if runtime.GOOS == "darwin" {
			appendFlag("CFLAGS", "-fno-profile-generate")
		}
	} else if pgoUse := strings.TrimSpace(os.Getenv("PURUST_PGO_USE")); pgoUse != "" {
		if abs, err := filepath.Abs(pgoUse); err == nil {
			pgoUse = abs
		}
		appendFlag("RUSTFLAGS", "-Cprofile-use="+pgoUse+" -Cllvm-args=-pgo-warn-missing-function")
		if runtime.GOOS == "darwin" {
			appendFlag("CFLAGS", "-fno-profile-use")
		}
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
