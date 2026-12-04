package Purust_Metrics

import "time"

var startTime = time.Now()

func Now() float64 {
	return float64(time.Since(startTime).Nanoseconds()) / 1e6
}
