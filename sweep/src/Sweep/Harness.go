package ffi

import (
	"fmt"
	"runtime"
	"time"
)

var lastNanos int64
var lastMallocs, lastBytes uint64

//go:noinline
func Prepared[A any](input A) A { return input }

func Measure[A any](thunk func(struct{}) A) A {
	var before, after runtime.MemStats
	runtime.GC()
	runtime.ReadMemStats(&before)
	start := time.Now()
	result := thunk(struct{}{})
	lastNanos = time.Since(start).Nanoseconds()
	runtime.ReadMemStats(&after)
	lastMallocs = after.Mallocs - before.Mallocs
	lastBytes = after.TotalAlloc - before.TotalAlloc
	return result
}

func MeasureEffect[A any](effect func() A) A {
	var before, after runtime.MemStats
	runtime.GC()
	runtime.ReadMemStats(&before)
	start := time.Now()
	result := effect()
	lastNanos = time.Since(start).Nanoseconds()
	runtime.ReadMemStats(&after)
	lastMallocs = after.Mallocs - before.Mallocs
	lastBytes = after.TotalAlloc - before.TotalAlloc
	return result
}

func Report(name string, size int32, digest int32) {
	fmt.Printf("%s\t%d\t%d\t%d\t%d\t%d\n", name, size, lastNanos, lastMallocs, lastBytes, digest)
}
