package Purust_Metrics

import (
	"os"
	"sync"
	"sync/atomic"
	"time"
)

var (
	purustMetricsStart   = time.Now()
	purustMetricsOnce    sync.Once
	purustMetricsQuiet   atomic.Bool
	purustMetricsVerbose atomic.Bool
)

func purustMetricsEnsureInit() {
	purustMetricsOnce.Do(func() {
		if os.Getenv("PURUST_QUIET") == "1" {
			purustMetricsQuiet.Store(true)
		}
		if os.Getenv("PURUST_VERBOSE") == "1" {
			purustMetricsVerbose.Store(true)
		}
	})
}

func Now() float64 {
	return float64(time.Since(purustMetricsStart).Nanoseconds()) / 1e6
}

func SetVerbosity(quiet bool, verbose bool) {
	purustMetricsEnsureInit()
	purustMetricsQuiet.Store(quiet)
	purustMetricsVerbose.Store(verbose)
	if quiet {
		_ = os.Setenv("PURUST_QUIET", "1")
	} else {
		_ = os.Setenv("PURUST_QUIET", "0")
	}
	if verbose {
		_ = os.Setenv("PURUST_VERBOSE", "1")
	} else {
		_ = os.Setenv("PURUST_VERBOSE", "0")
	}
}

func IsQuiet() bool {
	purustMetricsEnsureInit()
	return purustMetricsQuiet.Load()
}

func IsVerbose() bool {
	purustMetricsEnsureInit()
	return purustMetricsVerbose.Load()
}
