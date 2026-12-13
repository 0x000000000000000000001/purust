package Purust_Build

import (
	"os"
	"runtime"
	"strconv"
)

func purustDefaultBudget() int64 {
	n := runtime.NumCPU()
	if n < 1 {
		return 1
	}
	if n > 8 {
		return 8
	}
	return int64(n)
}

func purustParseJobs(envKey string, fallback int64) int64 {
	value := os.Getenv(envKey)
	if value == "" {
		return fallback
	}
	for i := 0; i < len(value); i++ {
		if value[i] < '0' || value[i] > '9' {
			return 1
		}
	}
	jobs, err := strconv.ParseInt(value, 10, 64)
	if err != nil || jobs < 1 || jobs > 64 {
		return 1
	}
	return jobs
}

func OptimizerConcurrency() int64 {
	return purustParseJobs("PURUST_PBO_JOBS", purustDefaultBudget())
}

func CodegenConcurrency() int64 {
	budget := OptimizerConcurrency()
	defCodegen := budget / 2
	if defCodegen < 1 {
		defCodegen = 1
	}
	if defCodegen > 4 {
		defCodegen = 4
	}
	return purustParseJobs("PURUST_CODEGEN_JOBS", defCodegen)
}
