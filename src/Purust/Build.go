package Purust_Build

import (
	"os"
	"strconv"
)

func purustParseJobs(envKey string) int64 {
	value := os.Getenv(envKey)
	if value == "" {
		return 1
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
	return purustParseJobs("PURUST_PBO_JOBS")
}

func CodegenConcurrency() int64 {
	return purustParseJobs("PURUST_CODEGEN_JOBS")
}
