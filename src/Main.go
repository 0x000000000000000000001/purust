package Main

import (
	"os"
	"runtime/pprof"
)

var cpuProfileFile *os.File

func CliArgs() []string {
	if len(os.Args) <= 1 {
		return []string{}
	}
	out := make([]string, len(os.Args)-1)
	copy(out, os.Args[1:])
	return out
}

func StartCpuProfile() {
	path := os.Getenv("PURUST_CPU_PROFILE")
	if path == "" || cpuProfileFile != nil {
		return
	}
	f, err := os.Create(path)
	if err != nil {
		return
	}
	if err := pprof.StartCPUProfile(f); err != nil {
		f.Close()
		return
	}
	cpuProfileFile = f
}

func StopCpuProfile() {
	if cpuProfileFile == nil {
		return
	}
	pprof.StopCPUProfile()
	cpuProfileFile.Close()
	cpuProfileFile = nil
}

func ExitFailure() {
	StopCpuProfile()
	os.Exit(1)
}
