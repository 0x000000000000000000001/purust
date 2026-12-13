package Purust_Parallel

import (
	"os"
	"runtime"
	"strconv"
	"sync"
	"sync/atomic"
)

type poolResult struct {
	val      any
	panicVal any
}

type JobPool struct {
	sem     chan struct{}
	results chan poolResult
}

type AnyFuture struct {
	done     chan struct{}
	val      any
	panicVal any
}

var IsNative = true

func DefaultJobs() int64 {
	if raw := os.Getenv("PURUST_PBO_JOBS"); raw != "" {
		if n, err := strconv.ParseInt(raw, 10, 64); err == nil && n >= 1 && n <= 32 {
			return n
		}
	}
	n := runtime.GOMAXPROCS(0)
	if n < 1 {
		return 1
	}
	if n > 8 {
		return 8
	}
	return int64(n)
}

func NewJobPool(jobs int64) *JobPool {
	if jobs < 1 {
		jobs = 1
	}
	return &JobPool{
		sem:     make(chan struct{}, jobs),
		results: make(chan poolResult, jobs*4+16),
	}
}

func ForkRaw(pool *JobPool, action func()) {
	pool.sem <- struct{}{}
	go func() {
		defer func() {
			if r := recover(); r != nil {
				pool.results <- poolResult{panicVal: r}
			}
			<-pool.sem
		}()
		action()
	}()
}

func CompleteJobImpl[A any](pool *JobPool, val A) {
	pool.results <- poolResult{val: val}
}

func FailJob(pool *JobPool, msg string) {
	pool.results <- poolResult{panicVal: msg}
}

func AwaitJobImpl[A any](pool *JobPool) func() A {
	return func() A {
		res := <-pool.results
		if res.panicVal != nil {
			panic(res.panicVal)
		}
		return res.val.(A)
	}
}

func SpawnFutureImpl[A any](pool *JobPool, thunk func() func() A) *AnyFuture {
	fut := &AnyFuture{done: make(chan struct{})}
	go func() {
		pool.sem <- struct{}{}
		defer func() {
			if r := recover(); r != nil {
				fut.panicVal = r
			}
			<-pool.sem
			close(fut.done)
		}()
		fut.val = thunk()()
	}()
	return fut
}

func AwaitFutureImpl[A any](fut *AnyFuture) func() A {
	return func() A {
		<-fut.done
		if fut.panicVal != nil {
			panic(fut.panicVal)
		}
		return fut.val.(A)
	}
}

func ParMapEffectImpl[A, B any](jobs int64, fn func(A) func() B, xs []A) func() []B {
	return func() []B {
		n := len(xs)
		if n == 0 {
			return nil
		}
		if n == 1 || jobs <= 1 {
			out := make([]B, n)
			for i := 0; i < n; i++ {
				out[i] = fn(xs[i])()
			}
			return out
		}
		workers := int(jobs)
		if workers > n {
			workers = n
		}
		out := make([]B, n)
		var next atomic.Int64
		var panicMu sync.Mutex
		var firstPanic any
		var wg sync.WaitGroup
		wg.Add(workers)
		for w := 0; w < workers; w++ {
			go func() {
				defer wg.Done()
				defer func() {
					if r := recover(); r != nil {
						panicMu.Lock()
						if firstPanic == nil {
							firstPanic = r
						}
						panicMu.Unlock()
					}
				}()
				for {
					i := int(next.Add(1) - 1)
					if i >= n {
						return
					}
					out[i] = fn(xs[i])()
				}
			}()
		}
		wg.Wait()
		if firstPanic != nil {
			panic(firstPanic)
		}
		return out
	}
}
