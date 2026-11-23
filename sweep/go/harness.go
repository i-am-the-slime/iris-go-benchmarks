package main

import (
	"fmt"
	"runtime"
	"time"
)

var lastNanos int64
var lastMallocs, lastBytes uint64

func measure[A any](thunk func() A) A {
	var before, after runtime.MemStats
	runtime.GC()
	runtime.ReadMemStats(&before)
	start := time.Now()
	result := thunk()
	lastNanos = time.Since(start).Nanoseconds()
	runtime.ReadMemStats(&after)
	lastMallocs = after.Mallocs - before.Mallocs
	lastBytes = after.TotalAlloc - before.TotalAlloc
	return result
}

func report(name string, size int, digest int) {
	fmt.Printf("%s\t%d\t%d\t%d\t%d\t%d\n", name, size, lastNanos, lastMallocs, lastBytes, digest)
}

// section runs work on inputs of size and 10*size, timing only work.
func section[I, O any](name string, size int, prepare func(int) I, work func(I) O, digest func(O) int) {
	for _, scaled := range []int{size, 10 * size} {
		input := prepare(scaled)
		output := measure(func() O { return work(input) })
		report(name, scaled, digest(output))
	}
}

func identity(x int) int { return x }
