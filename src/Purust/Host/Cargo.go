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
	if os.Getenv("RUST_MIN_STACK") == "" {
		cmd.Env = append(os.Environ(), "RUST_MIN_STACK=33554432")
	}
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
